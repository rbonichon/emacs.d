;;; mu4e-gmail-labels.el --- Mirror Gmail labels as mu labels -*- lexical-binding: t; -*-

;; Author: Richard Bonichon

;;; Commentary:
;; mbsync syncs every Gmail label as a maildir under /gmail (nested labels as
;; nested directories).  This keeps mu's own labels in step with them: a
;; message filed under the folder A/B C gets the labels A and B_C, on every
;; copy mu holds of it (Inbox, All Mail, the label folder itself), since
;; copies share their Message-ID.  Whitespace inside a label becomes `_'.
;;
;; The sync is state-based: it computes, per Message-ID, the labels the
;; folders call for, compares with the labels mu has, and only sends the
;; difference.  A label derived from some Gmail folder is "managed": it is
;; removed from a Gmail message that is no longer in any folder implying it
;; (including a managed label you added by hand).  Other labels, and messages
;; outside /gmail, are never touched.
;;
;; Writing labels needs mu's database lock, which mu4e's server holds.  When
;; there is something to change, the sync stops that server, runs
;; `mu labels update', and lets mu4e restart its server on the next command.
;; With nothing to change (the usual case), the server is left alone.
;;
;; Entry points:
;;   M-x mu4e-gmail-labels/sync   sync now
;;   runs by itself after each mu4e index (`mu4e-index-updated-hook'),
;;   unless `mu4e-gmail-labels/auto-sync' is nil.

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(declare-function mu4e-running-p "mu4e-server")
(declare-function mu4e--server-kill "mu4e-server")
(defvar mu4e-mu-binary)
(defvar mu4e-mu-home)
(defvar mu4e-maildir)
(defvar mu4e--server-process)

(defgroup mu4e-gmail-labels nil
  "Mirror Gmail labels (mbsync folders) as mu labels."
  :group 'mail)

(defcustom mu4e-gmail-labels/maildir "/gmail"
  "Maildir, relative to the mu root, holding the Gmail account."
  :type 'string)

(defcustom mu4e-gmail-labels/ignored-folders
  '("Inbox" "Deleted Messages" "Sent Messages")
  "Top-level Gmail folders that do not stand for a label.
Folders under [Gmail]/ are always ignored."
  :type '(repeat string))

(defcustom mu4e-gmail-labels/batch-size 100
  "Message-IDs per `mu labels update' call."
  :type 'integer)

(defcustom mu4e-gmail-labels/auto-sync t
  "When non-nil, sync after each mu4e index."
  :type 'boolean)

(defconst mu4e-gmail-labels--valid-rx
  "\\`[^-+\"'$,/\\\\`[:cntrl:][:blank:]][^\"'$,/\\\\`[:cntrl:][:blank:]]*\\'"
  "A label mu accepts (see VALID LABELS in mu-labels(1)).")

(defvar mu4e-gmail-labels--running nil
  "Non-nil while a sync is in progress.")

(defun mu4e-gmail-labels--log (fmt &rest args)
  "Append FMT/ARGS to the *mu4e-gmail-labels* buffer."
  (with-current-buffer (get-buffer-create "*mu4e-gmail-labels*")
    (goto-char (point-max))
    (insert
     (format-time-string "%F %T ") (apply #'format fmt args) "\n")))

(defun mu4e-gmail-labels--mu-args (&rest args)
  "ARGS for mu, preceded by --muhome when `mu4e-mu-home' is set."
  (append
   args
   (and (bound-and-true-p mu4e-mu-home)
        (list (concat "--muhome=" (expand-file-name mu4e-mu-home))))))

(defun mu4e-gmail-labels--mu-binary ()
  (or (bound-and-true-p mu4e-mu-binary) (executable-find "mu")))

(defun mu4e-gmail-labels/folder-labels (folder)
  "Labels implied by FOLDER, a path relative to the Gmail maildir.
E.g. \"Newsletters/feisty duck\" gives (\"Newsletters\" \"feisty_duck\")."
  (let ((parts (split-string folder "/" t)))
    (unless (or (null parts)
                (string-prefix-p "[Gmail]" (car parts))
                (and (null (cdr parts))
                     (member
                      (car parts) mu4e-gmail-labels/ignored-folders)))
      (seq-filter
       (lambda (label)
         (string-match-p mu4e-gmail-labels--valid-rx label))
       (mapcar
        (lambda (part)
          (replace-regexp-in-string
           "[[:space:]]+" "_" (string-trim part)))
        parts)))))

(defun mu4e-gmail-labels--folders ()
  "Gmail folders on disk, relative to the Gmail maildir.
Walks directories only, so the message files are never listed."
  (let ((root
         (expand-file-name (string-remove-prefix
                            "/" mu4e-gmail-labels/maildir)
                           (or (bound-and-true-p mu4e-maildir)
                               "~/.mail")))
        folders)
    (cl-labels
     ((walk
       (dir rel)
       (dolist (name (directory-files dir nil "\\`[^.]" t))
         (let ((path (expand-file-name name dir)))
           (when (and (file-directory-p path)
                      (not (member name '("cur" "new" "tmp"))))
             (let ((sub
                    (if rel
                        (concat rel "/" name)
                      name)))
               (when (file-directory-p (expand-file-name "cur" path))
                 (push sub folders))
               (walk path sub)))))))
     (when (file-directory-p root)
       (walk root nil)))
    folders))

(defun mu4e-gmail-labels--deltas (output managed)
  "Group Message-IDs by the label change they need.
OUTPUT is `mu find' output, one \"MSGID<TAB>LABELS<TAB>MAILDIR\" line per
message copy.  MANAGED is a hash set of the labels this library owns.
Return an alist (DELTA . MSGIDS), DELTA being mu's \"+a,-b\" syntax."
  (let ((want (make-hash-table :test #'equal))
        (have (make-hash-table :test #'equal))
        (prefix (concat mu4e-gmail-labels/maildir "/"))
        (groups (make-hash-table :test #'equal))
        result)
    (dolist (line (split-string output "\n" t))
      (pcase (split-string line "\t")
        (`(,msgid ,labels ,maildir . ,_)
         (unless (or (string-empty-p msgid)
                     (string-search "\"" msgid))
           (puthash
            msgid
            (seq-union
             (gethash msgid have) (split-string labels "," t))
            have)
           (puthash
            msgid
            (seq-union
             (gethash msgid want)
             (and (string-prefix-p prefix maildir)
                  (mu4e-gmail-labels/folder-labels
                   (substring maildir (length prefix)))))
            want)))))
    (maphash
     (lambda (msgid current)
       (let* ((wanted (gethash msgid want))
              (add (seq-difference wanted current))
              (del
               (seq-filter
                (lambda (l)
                  (and (gethash l managed) (not (member l wanted))))
                current)))
         (when (or add del)
           (let ((delta
                  (string-join (append
                                (mapcar
                                 (lambda (l) (concat "+" l))
                                 (sort add #'string<))
                                (mapcar
                                 (lambda (l) (concat "-" l))
                                 (sort del #'string<)))
                               ",")))
             (push msgid (gethash delta groups))))))
     have)
    (maphash
     (lambda (delta ids) (push (cons delta ids) result)) groups)
    result))

(defun mu4e-gmail-labels--commands (deltas)
  "`mu labels update' argument lists for DELTAS, in batches."
  (cl-loop
   for (delta . ids) in deltas append
   (cl-loop
    for batch in (seq-split ids mu4e-gmail-labels/batch-size) collect
    (mu4e-gmail-labels--mu-args
     "labels" "update"
     ;; copies of the message in other accounts stay as is
     (format "maildir:%s* AND (%s)"
             mu4e-gmail-labels/maildir
             (mapconcat (lambda (id) (format "msgid:\"%s\"" id)) batch
                        " OR "))
     (concat "--labels=" delta)))))

(defun mu4e-gmail-labels--stop-server ()
  "Stop mu4e's server, if it runs, so the database lock is free."
  (when (and (featurep 'mu4e-server) (mu4e-running-p))
    (let ((proc mu4e--server-process))
      (mu4e--server-kill)
      (with-timeout (5 (mu4e-gmail-labels--log
                        "server still alive after 5s"))
        (while (process-live-p proc)
          (accept-process-output proc 0.1))))))

(defun mu4e-gmail-labels--run (commands done retries)
  "Run the mu argument lists COMMANDS one after the other, then call DONE.
A command that fails to get the lock is retried, up to RETRIES times."
  (if (null commands)
      (funcall done t)
    (let ((buf (generate-new-buffer " *mu4e-gmail-labels-cmd*")))
      (make-process
       :name "mu4e-gmail-labels"
       :buffer buf
       :command (cons (mu4e-gmail-labels--mu-binary) (car commands))
       :sentinel
       (lambda (proc _event)
         (unless (process-live-p proc)
           (let ((code (process-exit-status proc))
                 (out
                  (with-current-buffer buf
                    (string-trim (buffer-string)))))
             (kill-buffer buf)
             (cond
              ((memq code '(0 2))
               (mu4e-gmail-labels--run (cdr commands) done retries))
              ((and (= code 19) (> retries 0))
               ;; lock still held: the server may not be gone yet
               (mu4e-gmail-labels--stop-server)
               (run-at-time 1 nil #'mu4e-gmail-labels--run
                            commands
                            done
                            (1- retries)))
              (t
               (mu4e-gmail-labels--log "mu %s failed (%d): %s"
                                       (string-join (car commands)
                                                    " ")
                                       code out)
               (funcall done nil))))))))))

;;;###autoload
(defun mu4e-gmail-labels/sync ()
  "Make mu's labels on Gmail messages match their Gmail folders.
See the commentary of mu4e-gmail-labels.el."
  (interactive)
  (if mu4e-gmail-labels--running
      (when (called-interactively-p 'interactive)
        (message "mu4e-gmail-labels: a sync is already running"))
    (setq mu4e-gmail-labels--running t)
    (let ((buf (generate-new-buffer " *mu4e-gmail-labels-find*"))
          (verbose (called-interactively-p 'interactive)))
      (condition-case err
          (make-process
           :name "mu4e-gmail-labels-find"
           :buffer buf
           :command
           (cons
            (mu4e-gmail-labels--mu-binary)
            (mu4e-gmail-labels--mu-args
             "find"
             "--nocolor"
             "--fields=i\tq\tm"
             (format "maildir:%s*" mu4e-gmail-labels/maildir)))
           :stderr (get-buffer-create " *mu4e-gmail-labels-stderr*")
           :sentinel
           (lambda (proc _event)
             (unless (process-live-p proc)
               (let ((code (process-exit-status proc))
                     (output
                      (with-current-buffer buf
                        (buffer-string))))
                 (kill-buffer buf)
                 (if (not (memq code '(0 2)))
                     (progn
                       (setq mu4e-gmail-labels--running nil)
                       (mu4e-gmail-labels--log "mu find failed (%d)"
                                               code))
                   (let ((managed (make-hash-table :test #'equal)))
                     (dolist (folder (mu4e-gmail-labels--folders))
                       (dolist (label
                                (mu4e-gmail-labels/folder-labels
                                 folder))
                         (puthash label t managed)))
                     (let* ((deltas
                             (mu4e-gmail-labels--deltas
                              output managed))
                            (count
                             (apply #'+
                                    (mapcar
                                     (lambda (d)
                                       (length (cdr d)))
                                     deltas))))
                       (if (null deltas)
                           (progn
                             (setq mu4e-gmail-labels--running nil)
                             (when verbose
                               (message
                                "mu4e-gmail-labels: labels up to date")))
                         (mu4e-gmail-labels--log
                          "relabelling %d message(s)"
                          count)
                         (mu4e-gmail-labels--stop-server)
                         (mu4e-gmail-labels--run
                          (mu4e-gmail-labels--commands deltas)
                          (lambda (ok)
                            (setq mu4e-gmail-labels--running nil)
                            (mu4e-gmail-labels--log
                             (if ok
                                 "relabelled %d message(s)"
                               "sync of %d message(s) stopped on an error")
                             count)
                            (message
                             "mu4e-gmail-labels: %s %d message(s)%s"
                             (if ok
                                 "relabelled"
                               "failed relabelling")
                             count
                             (if ok
                                 ""
                               ", see *mu4e-gmail-labels*")))
                          10)))))))))
        (error
         (setq mu4e-gmail-labels--running nil)
         (kill-buffer buf)
         (signal (car err) (cdr err)))))))

(defun mu4e-gmail-labels--after-index ()
  "Sync after a mu4e index, when `mu4e-gmail-labels/auto-sync' is set."
  (when mu4e-gmail-labels/auto-sync
    (mu4e-gmail-labels/sync)))

(with-eval-after-load 'mu4e
  (add-hook
   'mu4e-index-updated-hook #'mu4e-gmail-labels--after-index))

(provide 'mu4e-gmail-labels)
;;; mu4e-gmail-labels.el ends here
