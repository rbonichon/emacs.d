;;; claude-code-multi.el --- Named Claude instances and an instance list -*- lexical-binding: t; -*-

;; A thin layer over the native multi-instance support of
;; `claude-code' (stevemolitor/claude-code.el, 0.4+).  Upstream names each
;; instance's buffer `*claude:DIR:INSTANCE*' and derives the directory and
;; instance from that name, so everything here goes through its helpers
;; rather than creating buffers of its own.
;;
;;   M-x claude-code              → upstream; offers a new instance when one
;;                                  already runs for the directory
;;   <prefix> i                   → upstream `claude-code-new-instance'
;;   M-x claude-code-multi-new    → new instance with a given name, empty =
;;                                  auto-numbered (used by `rb/project-claude')
;;   M-x claude-code-multi-list   → tabulated list: switch / rename / kill
;;                                  (also `<prefix> l')
;;
;; Until 2026-10 this file reimplemented instances on top of claude-code
;; 0.1.0, which hard-coded a single `*claude*' buffer.

;;; Code:

(require 'claude-code)
(require 'cl-lib)
(require 'tabulated-list)

(defun claude-code-multi--instance-names (dir)
  "Names of the Claude instances running for DIR (\"default\" when unnamed)."
  (mapcar
   (lambda (buf)
     (or (claude-code--extract-instance-name-from-buffer-name
          (buffer-name buf))
         "default"))
   (claude-code--find-claude-buffers-for-directory dir)))

(defun claude-code-multi--auto-name (dir)
  "Return the next free numeric instance name for DIR: \"1\", \"2\", …"
  (let ((taken (claude-code-multi--instance-names dir))
        (i 1))
    (while (member (number-to-string i) taken)
      (setq i (1+ i)))
    (number-to-string i)))

;;;###autoload
(defun claude-code-multi-new (name &optional dir)
  "Start a new Claude instance called NAME in DIR and switch to it.
DIR defaults to the directory `claude-code' would use (the project root).
Called interactively, prompt for NAME; empty means auto-numbered."
  (interactive (list
                (read-string
                 "Claude instance name (empty = auto): ")))
  (let* ((dir (or dir (claude-code--directory)))
         (name
          (if (string-empty-p name)
              (claude-code-multi--auto-name dir)
            name)))
    (when (member name (claude-code-multi--instance-names dir))
      (user-error "Instance %s already runs for %s"
                  name
                  (abbreviate-file-name dir)))
    ;; Upstream asks for the instance name itself; answer for it, and pin
    ;; the directory the same way `claude-code-start-in-directory' does.
    (cl-letf (((symbol-function 'claude-code--directory)
               (lambda () dir))
              ((symbol-function
                'claude-code--prompt-for-instance-name)
               (lambda (&rest _) name)))
      (claude-code--start nil nil t t))))

;;;; Instance list (tabulated-list) — select / rename / kill

(defun claude-code-multi--list-entries ()
  "Build `tabulated-list-entries' from the live Claude instances."
  (mapcar
   (lambda (b)
     (let ((name (buffer-name b))
           (proc (get-buffer-process b)))
       (list
        b
        (vector
         (or (claude-code--extract-instance-name-from-buffer-name
              name)
             "default")
         (if (process-live-p proc)
             "live"
           "dead")
         (abbreviate-file-name
          (or (claude-code--extract-directory-from-buffer-name name)
              (buffer-local-value 'default-directory b)))))))
   (claude-code--find-all-claude-buffers)))

(defun claude-code-multi--tabulated-buffer ()
  "Return the instance buffer on the current line, or signal an error."
  (let ((b (tabulated-list-get-id)))
    (if (buffer-live-p b)
        b
      (user-error "No Claude instance on this line"))))

(defun claude-code-multi-list-switch ()
  "Switch to the Claude instance on the current line."
  (interactive)
  (pop-to-buffer (claude-code-multi--tabulated-buffer)))

(defun claude-code-multi-list-switch-other-window ()
  "Display the Claude instance on the current line in another window."
  (interactive)
  (switch-to-buffer-other-window
   (claude-code-multi--tabulated-buffer)))

(defun claude-code-multi-list-rename (new-name)
  "Rename the instance on the current line to NEW-NAME.
Only the instance part of the buffer name changes: upstream finds an
instance's directory from `*claude:DIR:INSTANCE*', so the rest must stay."
  (interactive (list
                (read-string
                 "New instance name: "
                 (claude-code--extract-instance-name-from-buffer-name
                  (buffer-name
                   (claude-code-multi--tabulated-buffer))))))
  (let* ((b (claude-code-multi--tabulated-buffer))
         (dir
          (claude-code--extract-directory-from-buffer-name
           (buffer-name b))))
    (when (string-empty-p new-name)
      (user-error "Instance name cannot be empty"))
    (when (member new-name (claude-code-multi--instance-names dir))
      (user-error "Instance %s already runs for %s" new-name dir))
    (with-current-buffer b
      (rename-buffer (format "*claude:%s:%s*" dir new-name))))
  (revert-buffer))

(defun claude-code-multi-list-kill ()
  "Kill the Claude instance on the current line."
  (interactive)
  (let ((b (claude-code-multi--tabulated-buffer)))
    (when (yes-or-no-p (format "Kill %s? " (buffer-name b)))
      (kill-buffer b)
      (revert-buffer))))

(defvar-keymap claude-code-multi-list-mode-map
  :doc
  "Keymap for `claude-code-multi-list-mode'."
  "RET"
  #'claude-code-multi-list-switch
  "o"
  #'claude-code-multi-list-switch-other-window
  "r"
  #'claude-code-multi-list-rename
  "k"
  #'claude-code-multi-list-kill
  "n"
  #'claude-code-multi-new
  "g"
  #'revert-buffer)

(defun claude-code-multi--update-header ()
  "Refresh the tab line to show the key hints.
The header line is left to `tabulated-list-mode' for the column titles."
  (setq-local
   tab-line-format
   " Claude instances — [RET switch] [o other window] [r rename] \
[k kill] [n new] [g refresh] [q quit]"))

(define-derived-mode
 claude-code-multi-list-mode
 tabulated-list-mode
 "Claude-List"
 "Major mode listing running Claude instances."
 (setq
  tabulated-list-format [("Instance" 20 t) ("Status" 6 t) ("Directory" 50 t)]
  tabulated-list-sort-key '("Directory" . nil)
  tabulated-list-entries #'claude-code-multi--list-entries)
 (claude-code-multi--update-header)
 (tabulated-list-init-header))

;;;###autoload
(defun claude-code-multi-list ()
  "Show a tabulated list of running Claude instances."
  (interactive)
  (let ((buf (get-buffer-create "*claude instances*")))
    (with-current-buffer buf
      (claude-code-multi-list-mode)
      (tabulated-list-print))
    (pop-to-buffer buf)))

;; `l' is free in the upstream command map (`n' is its send-escape, `i' its
;; new-instance).
(define-key
 claude-code-command-map (kbd "l") #'claude-code-multi-list)

(provide 'claude-code-multi)
;;; claude-code-multi.el ends here
