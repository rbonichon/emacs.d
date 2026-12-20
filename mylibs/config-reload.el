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
;; - The features built by nix (~/.emacs.d/features, see
;;   nix-config/home/modules/emacs/features.nix): a switch deploys them and
;;   its activation step loads them again.  While editing a fragment in the
;;   repo, `rb/config-try-fragment' loads it at once, without a rebuild.
;;
;; - The package set: home-manager's activation calls
;;   `rb/config-after-switch' with the new Emacs, and restarts the daemon
;;   or notifies, from the answer (see nix-config/home/modules/emacs).  Same
;;   Emacs binary, other packages: the new packages directory is adopted in
;;   place (`load-path' & co., like twist.el), and a restart is asked for
;;   only when an already loaded library changed.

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

;;;; Trying a fragment before the switch

(declare-function org-babel-tangle-file "ob-tangle" (file &optional target-file lang-re))

(defun rb/config-try-fragment (&optional org)
  "Tangle the org fragment ORG and load it now, without a rebuild.
ORG defaults to the visited file, saved first.  Not compiled and not
checked: the next switch builds it for real, and makes it official."
  (interactive)
  (let ((org (or org buffer-file-name (user-error "Not visiting a file"))))
    (when (and buffer-file-name (string= org buffer-file-name))
      (save-buffer))
    (require 'ob-tangle)
    (let ((tangled (make-temp-file "rb-try-" nil ".el"))
          (file (make-temp-file "rb-try-" nil ".el")))
      (unwind-protect
          (progn
            (org-babel-tangle-file org tangled "emacs-lisp")
            (with-temp-file file
              (insert ";;; -*- lexical-binding: t; -*-\n")
              (insert-file-contents tangled))
            (load file nil t t)
            (message "Loaded %s; the next switch makes it official"
                     (file-name-nondirectory org)))
        (delete-file tangled)
        (delete-file file)))))

;;;; After a home-manager switch

(defvar rb/config--bin-directory invocation-directory
  "The Emacs whose packages this daemon uses: its own, or the last adopted.")

(defun rb/config--deps-directory ()
  "The `-emacs-packages-deps' directory this daemon's packages come from."
  (seq-some
   (lambda (d)
     (and (string-match "\\`/nix/store/[^/]+-emacs-packages-deps" d)
          (match-string 0 d)))
   load-path))

(defun rb/config--swap-prefix (old new list)
  "LIST with every entry under OLD replaced by the same path under NEW."
  (mapcar (lambda (d)
            (if (and (stringp d) (string-prefix-p old d))
                (concat new (substring d (length old)))
              d))
          list))

(defun rb/config--adopt-packages (old new)
  "Use the packages directory NEW instead of OLD, in place.
Returns the libraries loaded from OLD that differ in NEW: those keep
running their old code until a restart.  Package directories carry
their version, so `load-path' is rebuilt from NEW's, as at startup and
at the position OLD's held; other lists only swap the prefix."
  (let ((changed nil)
        (elpa (expand-file-name "share/emacs/site-lisp/elpa" new)))
    ;; A library loaded from OLD whose file in NEW is the same (same store
    ;; path behind the link) is recorded as loaded from NEW: Emacs 31's
    ;; `require-with-check' (eglot requiring project, …) errors when a
    ;; feature's file differs from the one `load-path' finds now.
    (setq load-history
          (mapcar
           (lambda (entry)
             (let ((file (car entry)))
               (if (not (and (stringp file) (string-prefix-p old file)))
                   entry
                 (let ((same (concat new (substring file (length old)))))
                   (cond
                    ((and (file-exists-p same)
                          (equal (file-truename file) (file-truename same)))
                     (cons same (cdr entry)))
                    ;; Not site-lisp/subdirs.el nor site-start.el: generated
                    ;; anew for every packages directory, loaded once.
                    ((member (file-name-base file) '("subdirs" "site-start"))
                     entry)
                    (t
                     (push (file-name-base file) changed)
                     entry))))))
           load-history))
    (let* ((pos (seq-position load-path old #'string-prefix-p))
           (kept (seq-remove (lambda (d) (string-prefix-p old d)) load-path))
           (site-lisp (expand-file-name "share/emacs/site-lisp" new))
           ;; What startup does: nixpkgs' subdirs.el lists every directory.
           (added (cons site-lisp
                        (let ((load-path nil))
                          (load (expand-file-name "subdirs.el" site-lisp) nil t t)
                          load-path))))
      (setq load-path
            (if pos
                (append (seq-take kept pos) added (seq-drop kept pos))
              (append added kept))))
    (setq native-comp-eln-load-path
          (rb/config--swap-prefix old new native-comp-eln-load-path))
    (setq exec-path (rb/config--swap-prefix old new exec-path))
    ;; Package directories kept as paths by packages already loaded.
    (defvar yas-snippet-dirs)
    (when (boundp 'yas-snippet-dirs)
      (setq yas-snippet-dirs (rb/config--swap-prefix old new yas-snippet-dirs)))
    (defvar yasnippet-snippets-dir)
    (when (boundp 'yasnippet-snippets-dir)
      (setq yasnippet-snippets-dir
            (car (rb/config--swap-prefix old new (list yasnippet-snippets-dir)))))
    (setenv "PATH" (string-join
                    (rb/config--swap-prefix old new (split-string (getenv "PATH") ":"))
                    ":"))
    (defvar Info-directory-list)
    (when (bound-and-true-p Info-directory-list)
      (setq Info-directory-list
            (append (seq-remove (lambda (d) (and (stringp d) (string-prefix-p old d)))
                                Info-directory-list)
                    (seq-filter (lambda (d) (file-exists-p (expand-file-name "dir" d)))
                                (directory-files elpa t "\\`[^.]")))))
    ;; Packages new in NEW: their autoloads.  Descriptors are read again
    ;; from NEW; packages already active are not activated twice.
    (defvar package-directory-list)
    (setq package-directory-list
          (rb/config--swap-prefix old new package-directory-list))
    (defvar package-alist)
    (setq package-alist nil)
    (defvar package--activated)
    (let ((package--activated nil))
      (package-activate-all))
    (delete-dups changed)))

(defun rb/config-after-switch (new-bin-directory &optional new-emacs new-deps)
  "What the daemon needs after a switch whose Emacs is in NEW-BIN-DIRECTORY.
NEW-EMACS is the new unwrapped Emacs binary and NEW-DEPS its packages
directory.  Returns:
- \"same\": this Emacs is that one, or was adopted already;
- \"adopted\": same binary, new packages adopted in place, and no loaded
  library changed;
- \"restart\": a restart is needed and no client frame is open;
- \"busy\": a restart is needed while frames are open (the user is told)."
  (let ((old-deps (rb/config--deps-directory))
        (changed t))
    (cond
     ((string= (file-name-as-directory new-bin-directory)
               (file-name-as-directory rb/config--bin-directory))
      "same")
     ((and new-emacs new-deps old-deps
           (string= new-emacs (car command-line-args))
           (progn
             (setq changed (rb/config--adopt-packages old-deps new-deps))
             (setq rb/config--bin-directory new-bin-directory)
             (null changed)))
      "adopted")
     ((seq-some (lambda (f) (frame-parameter f 'client)) (frame-list))
      (message "Emacs %s changed: restart the daemon when convenient"
               (if (listp changed)
                   (format "libraries %s" (string-join changed ", "))
                 "binary"))
      "busy")
     (t
      "restart"))))

;; Loaded from init.el on every start and every reload: switching the mode
;; on again only replaces the watches.
(rb/config-auto-reload-mode 1)

(provide 'config-reload)
;;; config-reload.el ends here
