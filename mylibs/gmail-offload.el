;;; gmail-offload.el --- Keep mail locally, remove it from Gmail -*- lexical-binding: t; -*-

;; Author: Richard Bonichon

;;; Commentary:
;; Front end to the `gmail-offload' command (nix-config,
;; home/profiles/gmail-offload.py).  For each message it:
;;   1. copies it to ~/.mail/archive/gmail, which mbsync does not sync but
;;      mu and notmuch index;
;;   2. moves it to Gmail's Trash over IMAP (out of every label at once);
;;   3. deletes the synced copies under ~/.mail/gmail.
;;
;; mu4e: `K' marks a message (headers or view), `x' executes as usual.
;;   All offload marks of one `x' go to a single `gmail-offload' run.
;; notmuch: `K' offloads the message (show) or the thread(s) at point or in
;;   the region (search), after a confirmation.
;;
;; Offloaded messages stay in Gmail's Trash for 30 days.  To expunge them
;; from the Trash too: C-u K in notmuch, or set `gmail-offload/purge'.
;; The output of each run goes to the *gmail-offload* buffer.

(require 'cl-lib)
(require 'subr-x)

(declare-function mu4e-message-field "mu4e-message")
(declare-function mu4e-headers-mark-and-next "mu4e-headers")
(declare-function mu4e-update-index "mu4e-update")
(declare-function mu4e--view-in-headers-context "mu4e-view")
(declare-function notmuch-show-get-message-id "notmuch-show")
(declare-function notmuch-search-find-thread-id-region "notmuch")
(declare-function notmuch-search-find-thread-id "notmuch")
(declare-function notmuch-refresh-this-buffer "notmuch-lib")
(defvar mu4e-marks)
(defvar mu4e-headers-mode-map)
(defvar mu4e-view-mode-map)
(defvar notmuch-search-mode-map)
(defvar notmuch-show-mode-map)

(defgroup gmail-offload nil
  "Keep mail locally, remove it from Gmail."
  :group 'mail)

(defcustom gmail-offload/program "gmail-offload"
  "The `gmail-offload' command."
  :type 'string)

(defcustom gmail-offload/maildir (expand-file-name "~/.mail/gmail/")
  "Synced Gmail maildir; only files under it are offloaded."
  :type 'directory)

(defcustom gmail-offload/purge nil
  "When non-nil, also expunge offloaded messages from Gmail's Trash.
Without it they stay in the Trash, recoverable, for 30 days."
  :type 'boolean)

(defvar gmail-offload--pending nil
  "Files collected by the mu4e mark during one `mu4e-mark-execute-all'.")

(defun gmail-offload--gmail-files (files)
  "FILES that are synced Gmail copies."
  (let ((root
         (file-name-as-directory
          (expand-file-name gmail-offload/maildir))))
    (seq-filter
     (lambda (f) (string-prefix-p root (expand-file-name f))) files)))

(defun gmail-offload--run (files purge done)
  "Run gmail-offload on FILES (PURGE as --purge), then call DONE with success."
  (let ((buf (get-buffer-create "*gmail-offload*")))
    (with-current-buffer buf
      (goto-char (point-max))
      (insert
       (format-time-string "\n== %F %T ")
       (format "%d file(s)\n" (length files))))
    (make-process
     :name "gmail-offload"
     :buffer buf
     :command
     (append
      (list gmail-offload/program) (and purge '("--purge")) files)
     :sentinel
     (lambda (proc _event)
       (unless (process-live-p proc)
         (let ((ok (zerop (process-exit-status proc)))
               (summary
                (with-current-buffer (process-buffer proc)
                  (save-excursion
                    (goto-char (point-max))
                    (forward-line -1)
                    (string-trim (thing-at-point 'line t))))))
           (message "gmail-offload: %s%s"
                    summary
                    (if ok
                        ""
                      " — errors, see *gmail-offload*"))
           (funcall done ok)))))))

;;;; mu4e

(defun gmail-offload--mu4e-action (_docid msg _target)
  (let ((path (mu4e-message-field msg :path)))
    (if (gmail-offload--gmail-files (list path))
        (push path gmail-offload--pending)
      (message "gmail-offload: %s is not a Gmail message, skipped"
               path))))

(defun gmail-offload--mu4e-execute (orig &rest args)
  "Around `mu4e-mark-execute-all': run one gmail-offload for the batch."
  (let ((gmail-offload--pending nil))
    (prog1 (apply orig args)
      (when gmail-offload--pending
        (gmail-offload--run
         (nreverse gmail-offload--pending)
         gmail-offload/purge
         (lambda (_ok) (mu4e-update-index)))))))

(defun gmail-offload/mu4e-mark ()
  "Mark the message at point to be kept locally and removed from Gmail."
  (interactive)
  (if (derived-mode-p 'mu4e-view-mode)
      (mu4e--view-in-headers-context
       (mu4e-headers-mark-and-next 'offload))
    (mu4e-headers-mark-and-next 'offload)))

(with-eval-after-load 'mu4e
  (add-to-list
   'mu4e-marks
   '(offload
     :char ("K" . "⇣")
     :prompt "Keep locally, remove from Gmail"
     :show-target (lambda (_target) "local archive")
     :action gmail-offload--mu4e-action))
  (advice-add
   'mu4e-mark-execute-all
   :around #'gmail-offload--mu4e-execute)
  (define-key
   mu4e-headers-mode-map (kbd "K") #'gmail-offload/mu4e-mark)
  (define-key mu4e-view-mode-map (kbd "K") #'gmail-offload/mu4e-mark))

;;;; notmuch

(defun gmail-offload--notmuch-files (query)
  "Synced Gmail files of the messages matching QUERY."
  ;; notmuch may lag behind renames by mu4e/mbsync: keep files that exist
  (seq-filter
   #'file-exists-p
   (gmail-offload--gmail-files
    (process-lines "notmuch" "search" "--output=files" query))))

(defun gmail-offload/notmuch (purge)
  "Keep the message (show) or threads (search) locally, remove them from Gmail.
With a prefix argument PURGE, also expunge them from Gmail's Trash."
  (interactive (list (or current-prefix-arg gmail-offload/purge)))
  (let* ((query
          (pcase major-mode
            ('notmuch-show-mode (notmuch-show-get-message-id))
            ('notmuch-search-mode
             (string-join (if (use-region-p)
                              (notmuch-search-find-thread-id-region
                               (region-beginning) (region-end))
                            (list (notmuch-search-find-thread-id)))
                          " or "))
            (_
             (user-error "Not in a notmuch show or search buffer"))))
         (files (gmail-offload--notmuch-files query))
         (buf (current-buffer)))
    (cond
     ((null files)
      (message "gmail-offload: no Gmail copy to offload"))
     ((y-or-n-p
       (format "Keep %d file(s) locally and %s them on Gmail? "
               (length files)
               (if purge
                   "PURGE"
                 "trash")))
      (gmail-offload--run
       files purge
       (lambda (_ok)
         (make-process
          :name "notmuch-new"
          :command '("notmuch" "new" "--quiet")
          :sentinel
          (lambda (p _e)
            (unless (process-live-p p)
              (when (buffer-live-p buf)
                (with-current-buffer buf
                  (notmuch-refresh-this-buffer))))))))))))

(with-eval-after-load 'notmuch
  (define-key
   notmuch-search-mode-map (kbd "K") #'gmail-offload/notmuch)
  (define-key
   notmuch-show-mode-map (kbd "K") #'gmail-offload/notmuch))

(provide 'gmail-offload)
;;; gmail-offload.el ends here
