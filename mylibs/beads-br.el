;;; beads-br.el --- Make beads.el work with br (beads_rust) 0.7 -*- lexical-binding: t; -*-

;; beads.el (ctietze/beads.el) ships a br backend, but it has drifted from
;; br 0.7.  Without this file, show/ready/close/stats work while list,
;; create, update and every filtered view fail:
;;
;;   - beads-client passes the backend alists with string keys ("title"),
;;     which the br backend reads as symbols: `symbolp "title"' on create;
;;   - several flags keep bd's names: --issue-type is br's --type,
;;     --sort-policy is --sort, --add-labels is --add-label, and list/ready
;;     filter with --label where create takes --labels;
;;   - `br list --json' wraps the issues in {"issues": [...], "total": ...}
;;     where beads.el expects the bare array.
;;
;; Checked on 2026-10-12 against beads.el f7ab243 (identical to upstream
;; main that day) and br 0.7.1.  Both advices hook internal functions:
;; recheck after updating beads.el, and delete this file once upstream
;; catches up.
;;
;; Still unsupported with br, shim or not: comments, reopen, the activity
;; feed (not in the backend's op list), and epic-scoped lists (`br list'
;; has no --parent).

;;; Code:

(defconst beads-br-flag-renames
  '(("--issue-type" . "--type")
    ("--sort-policy" . "--sort")
    ("--dependencies" . "--deps")
    ("--add-labels" . "--add-label")
    ("--remove-labels" . "--remove-label"))
  "Flags emitted by beads.el under bd's names, mapped to br's.")

(defun beads-br--op-to-cli-args (orig operation args)
  "Call ORIG for OPERATION with ARGS' keys interned, then rename flags to br's."
  (let ((args (mapcar (lambda (pair)
                        (if (stringp (car pair))
                            (cons (intern (car pair)) (cdr pair))
                          pair))
                      args))
        (renames (if (member operation '("list" "ready"))
                     (cons '("--labels" . "--label") beads-br-flag-renames)
                   beads-br-flag-renames)))
    (mapcar (lambda (arg) (or (cdr (assoc arg renames)) arg))
            (funcall orig operation args))))

(defun beads-br--unwrap-issues-envelope (result)
  "Return the issue list inside br's {\"issues\": [...]} RESULT envelope."
  (if (and (consp result) (assq 'issues result) (assq 'total result))
      (append (alist-get 'issues result) nil)
    result))

(with-eval-after-load 'beads-backend-br
  (advice-add 'beads-backend-br--operation-to-cli-args
              :around #'beads-br--op-to-cli-args))

(with-eval-after-load 'beads-backend
  (advice-add 'beads-backend-cli-execute
              :filter-return #'beads-br--unwrap-issues-envelope))

(provide 'beads-br)
;;; beads-br.el ends here
