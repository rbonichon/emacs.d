;;; config-reload.el --- Reload the configuration in a running Emacs  -*- lexical-binding: t; -*-

;;; Commentary:

;; The daemon runs under systemd (home-manager's services.emacs, started
;; with the graphical session).  Two ways a change reaches it:
;;
;; - The configuration (init.el, the literate org files, mylibs/*.el):
;;   `rb/config-reload' loads init.el again, which re-tangles the org files
;;   that changed and loads everything in the same order as at startup.
;;   `rb/config-auto-reload-mode' does it on its own when one of those files
;;   changes on disk, whoever writes it.  Best effort: whatever ran before
;;   an error stays applied, and code that is not safe to run twice (a
;;   lambda added to a hook, a timer started at load time) runs twice.
;;
;; - The package set (a package added or removed, an Emacs bump): a running
;;   Emacs cannot swap it.  home-manager's activation calls
;;   `rb/config-after-switch' with the new Emacs's bin directory, and
;;   restarts the daemon or notifies, from the answer (see
;;   nix-config/home/modules/emacs.nix).

;;; Code:

(require 'filenotify)
(require 'seq)

(defgroup rb/config-reload nil
  "Reloading the configuration in a running Emacs."
  :group 'initialization)

(defcustom rb/config-reload-files
  '("init.el" "emacs.org" "orgmode.org" "misc.org")
  "Files of `user-emacs-directory' whose change triggers a reload.
The .el files tangled from the org files are not listed: the reload
itself writes them."
  :type '(repeat string))

(defcustom rb/config-reload-delay 1.0
  "Seconds of quiet after a change before reloading.
Saving writes several events (backup, rename, write); one reload
follows them all."
  :type 'number)

(defvar rb/config--reloading nil
  "Non-nil while a reload runs, so that its own writes are ignored.")

(defun rb/config-reload ()
  "Load `user-init-file' again: the whole configuration, best effort."
  (interactive)
  (let ((rb/config--reloading t))
    (condition-case err
        (progn
          (load user-init-file nil 'nomessage)
          (when (fboundp 'yas-reload-all)
            (yas-reload-all))
          (message "Configuration reloaded"))
      (error
       (message "Configuration reload failed: %s"
                (error-message-string err))
       (rb/config--notify
        "Emacs: configuration reload failed"
        (error-message-string err))))))

(defun rb/config--notify (summary body)
  "Desktop notification SUMMARY with BODY, if notify-send exists."
  (when (executable-find "notify-send")
    (call-process "notify-send"
                  nil
                  0
                  nil
                  "--app-name=Emacs"
                  summary
                  body)))

;;;; Reload on change

(defvar rb/config--watches nil
  "File-notify descriptors of `rb/config-auto-reload-mode'.")

(defvar rb/config--reload-timer nil
  "Pending debounced reload.")

(defun rb/config--interesting-p (file)
  "Whether a change to FILE should reload the configuration."
  (let ((name (file-name-nondirectory file)))
    (or (member name rb/config-reload-files)
        (and (string-suffix-p ".el" name)
             (string=
              (file-name-nondirectory
               (directory-file-name (file-name-directory file)))
              "mylibs")))))

(defun rb/config--on-change (event)
  "Schedule a reload when EVENT touches a configuration file."
  (pcase-let ((`(,_ ,action ,file . ,rest) event))
    (when (and (not rb/config--reloading)
               (memq action '(created changed renamed))
               (or (rb/config--interesting-p file)
                   (and rest (rb/config--interesting-p (car rest)))))
      (when (timerp rb/config--reload-timer)
        (cancel-timer rb/config--reload-timer))
      (setq rb/config--reload-timer
            (run-with-timer
             rb/config-reload-delay nil #'rb/config-reload)))))

(defun rb/config--unwatch ()
  (mapc #'file-notify-rm-watch rb/config--watches)
  (setq rb/config--watches nil))

;; Directories rather than files: saving replaces the file (backup by
;; rename), and a watch on the file itself would die with the old inode.
(define-minor-mode rb/config-auto-reload-mode
  "Reload the configuration when one of its files changes on disk."
  :global
  t
  (rb/config--unwatch)
  (when rb/config-auto-reload-mode
    (dolist (dir
             (list
              user-emacs-directory
              (expand-file-name "mylibs" user-emacs-directory)))
      (push (file-notify-add-watch
             dir '(change) #'rb/config--on-change)
            rb/config--watches))))

;;;; After a home-manager switch

(defun rb/config-after-switch (new-bin-directory)
  "What the daemon needs after a switch whose Emacs is in NEW-BIN-DIRECTORY.
Returns \"same\" when this Emacs is that one (nothing to do: package set
unchanged), \"restart\" when it differs and no client frame is open, and
\"busy\" when it differs while frames are open, after telling the user."
  (cond
   ((string=
     (file-name-as-directory new-bin-directory)
     (file-name-as-directory invocation-directory))
    "same")
   ((seq-some (lambda (f) (frame-parameter f 'client)) (frame-list))
    (message
     "Emacs packages changed: restart the daemon when convenient")
    "busy")
   (t
    "restart")))

;; Loaded from init.el on every start and every reload: switching the mode
;; on again only replaces the watches.
(rb/config-auto-reload-mode 1)

(provide 'config-reload)
;;; config-reload.el ends here
