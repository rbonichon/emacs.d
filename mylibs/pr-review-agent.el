;;; pr-review-agent.el --- Send pr-review comments to a coding agent -*- lexical-binding: t; -*-

;; Author: Richard Bonichon

;;; Commentary:
;; On a comment in a `pr-review' buffer (a review-thread comment, a PR
;; conversation comment, or a review body), hand it to a coding agent
;; running in the PR's local checkout:
;;
;;   C-c C-a a   analyze   is the comment right, what would addressing it take
;;   C-c C-a f   fix       implement it in one commit whose body carries the
;;                         comment URL, then review/fix until a review round
;;                         finds nothing (`pr-review-agent-fix-max-rounds')
;;   C-c C-a r   respond   reply on the forge; mentions the commit that fixed
;;                         it by default — the one whose message contains the
;;                         comment URL, which is what `fix' writes.  C-u to
;;                         pick another commit or none.
;;
;; The same three are on `embark-act' (a / f / r) when point is on a comment.
;;
;; Everything is asynchronous: the request is typed into the agent's
;; terminal and Emacs returns at once; the agent queues requests sent while
;; it is busy.  The agent is claude-code.el today; another one only needs a
;; function for `pr-review-agent-send-function'.
;;
;; The checkout is found, in order, from `pr-review-agent-repo-directories',
;; the pr-review buffer's own directory, the directories of running Claude
;; instances, or by asking (remembered for the session).  A checkout counts
;; when one of its git remotes names OWNER/REPO.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'magit-section)
(require 'pr-review-common)

(declare-function claude-code--find-claude-buffers-for-directory "claude-code")
(declare-function claude-code--find-all-claude-buffers "claude-code")
(declare-function claude-code--extract-directory-from-buffer-name "claude-code")
(declare-function claude-code--select-buffer-from-choices "claude-code")
(declare-function claude-code--term-send-string "claude-code")
(defvar claude-code-terminal-backend)
(defvar embark-general-map)
(defvar embark-target-finders)
(defvar embark-keymap-alist)
(defvar pr-review-mode-map)

(defgroup pr-review-agent nil
  "Send pr-review comments to a coding agent."
  :group 'tools)

(defcustom pr-review-agent-send-function #'pr-review-agent-send-claude-code
  "Function called with (DIRECTORY PROMPT) to hand PROMPT to an agent.
DIRECTORY is the PR's local checkout.  It must return without waiting
for the agent to finish."
  :type 'function)

(defcustom pr-review-agent-repo-directories nil
  "Alist of (\"OWNER/REPO\" . DIRECTORY): local checkout of each repository."
  :type '(alist :key-type string :value-type directory))

(defcustom pr-review-agent-fix-max-rounds 3
  "Most review/fix rounds the agent runs after committing a fix."
  :type 'integer)

(defvar pr-review-agent--session-directories nil
  "Checkouts chosen by hand this session, same shape as the defcustom.")

;;;; The comment at point

(defun pr-review-agent--heading (section)
  "Heading text of SECTION, trimmed."
  (string-trim
   (buffer-substring-no-properties (oref section start)
                                   (or (oref section content) (oref section end)))))

(defun pr-review-agent--anchor (section)
  "URL fragment of the comment shown by SECTION, or nil."
  (when-let ((id (and (slot-exists-p section 'databaseId)
                      (oref section databaseId))))
    (if (eq pr-review--forge 'gitlab)
        (format "note_%s" id)
      (cond ((pr-review--review-thread-item-section-p section)
             (format "discussion_r%s" id))
            ((pr-review--comment-section-p section)
             (format "issuecomment-%s" id))
            ((pr-review--review-section-p section)
             (format "pullrequestreview-%s" id))))))

(defun pr-review-agent--comment-at-point ()
  "Plist describing the comment at point in a pr-review buffer, or nil.
On a thread heading, the thread's first comment is the one acted on."
  (when-let* (((derived-mode-p 'pr-review-mode))
              (section (magit-current-section)))
    (when (and (pr-review--review-thread-section-p section)
               (oref section children))
      (setq section (car (oref section children))))
    (when (or (pr-review--review-thread-item-section-p section)
              (pr-review--comment-section-p section)
              (pr-review--review-section-p section))
      (let* ((thread (and (pr-review--review-thread-item-section-p section)
                          (oref section parent)))
             (pr-url (or (alist-get 'url pr-review--pr-info)
                         (alist-get 'webUrl pr-review--pr-info)))
             (anchor (pr-review-agent--anchor section)))
        (list :section section
              :kind (cond (thread 'thread)
                          ((pr-review--comment-section-p section) 'comment)
                          (t 'review))
              :forge (or pr-review--forge 'github)
              :repo (format "%s/%s" (nth 0 pr-review--pr-path) (nth 1 pr-review--pr-path))
              :number (nth 2 pr-review--pr-path)
              :pr-url pr-url
              :url (if anchor (concat pr-url "#" anchor) pr-url)
              :database-id (oref section databaseId)
              ;; GitHub takes replies on the thread's first comment only.
              :thread-root-id (and thread
                                   (oref (car (oref thread children)) databaseId))
              :head (or (alist-get 'headRefName pr-review--pr-info)
                        (alist-get 'sourceBranch pr-review--pr-info))
              :base (or (alist-get 'baseRefName pr-review--pr-info)
                        (alist-get 'targetBranch pr-review--pr-info))
              ;; "path:line - RESOLVED - OUTDATED"
              :location (and thread (pr-review-agent--heading thread))
              ;; The whole thread gives the agent the back-and-forth.
              :text (string-join
                     (mapcar (lambda (s)
                               (format "%s\n%s" (pr-review-agent--heading s)
                                       (string-trim (or (oref s body) ""))))
                             (if thread (oref thread children) (list section)))
                     "\n\n"))))))

(defun pr-review-agent--comment-or-error ()
  (or (pr-review-agent--comment-at-point)
      (user-error "pr-review-agent: point is not on a comment")))

;;;; The local checkout

(defun pr-review-agent--checkout-p (dir repo)
  "Non-nil if DIR is a git checkout with a remote naming REPO (OWNER/REPO)."
  (and dir (file-directory-p dir)
       (let ((default-directory dir))
         (with-temp-buffer
           (and (zerop (call-process "git" nil t nil "remote" "-v"))
                (string-match-p (concat "[/:]" (regexp-quote repo) "\\(?:\\.git\\)?[ \t]")
                                (buffer-string)))))))

(defun pr-review-agent--toplevel (dir)
  (let ((default-directory dir))
    (with-temp-buffer
      (when (zerop (call-process "git" nil t nil "rev-parse" "--show-toplevel"))
        (file-name-as-directory (string-trim (buffer-string)))))))

(defun pr-review-agent--directory (repo)
  "Local checkout of REPO (OWNER/REPO)."
  (let ((dir
         (or (cdr (assoc repo pr-review-agent-repo-directories))
             (cdr (assoc repo pr-review-agent--session-directories))
             (and (pr-review-agent--checkout-p default-directory repo)
                  (pr-review-agent--toplevel default-directory))
             (and (fboundp 'claude-code--find-all-claude-buffers)
                  (seq-find (lambda (d) (pr-review-agent--checkout-p d repo))
                            (delete-dups
                             (delq nil (mapcar (lambda (b)
                                                 (claude-code--extract-directory-from-buffer-name
                                                  (buffer-name b)))
                                               (claude-code--find-all-claude-buffers))))))
             (let ((d (read-directory-name (format "Local checkout of %s: " repo))))
               (unless (pr-review-agent--checkout-p d repo)
                 (user-error "pr-review-agent: %s has no remote for %s" d repo))
               (setq d (pr-review-agent--toplevel d))
               (push (cons repo d) pr-review-agent--session-directories)
               d))))
    (file-name-as-directory (expand-file-name dir))))

;;;; Prompts

(defun pr-review-agent--context (c)
  "The part of every prompt that says which comment, on which PR."
  (concat
   (format "PR: %s (%s#%s, branch %s into %s)\n"
           (plist-get c :pr-url) (plist-get c :repo) (plist-get c :number)
           (plist-get c :head) (plist-get c :base))
   (format "Comment: %s\n" (plist-get c :url))
   (when-let ((loc (plist-get c :location)))
     (format "Location: %s\n" loc))
   (format "\n%s:\n\n%s\n"
           (if (eq (plist-get c :kind) 'thread) "Review thread" "Comment")
           (plist-get c :text))))

(defun pr-review-agent--branch-step (c)
  (format "Work on the PR branch `%s': if another branch is checked out, run \
`gh pr checkout %s' when the working tree is clean, and stop and tell me if \
it is not."
          (plist-get c :head) (plist-get c :number)))

(defun pr-review-agent--analyze-prompt (c)
  (concat
   "Analyze this pull-request review comment.\n\n"
   (pr-review-agent--context c)
   "\nRead the code it is about as it stands on the PR branch. Tell me whether \
the comment is right, partly right or wrong, and why; what addressing it \
would take; and the options with their trade-offs, with your recommendation. \
Do not change any file, commit, push or post anything."))

(defun pr-review-agent--fix-prompt (c)
  (concat
   "Address this pull-request review comment.\n\n"
   (pr-review-agent--context c)
   "\nSteps:\n"
   "1. " (pr-review-agent--branch-step c) "\n"
   "2. Implement what the comment asks (or the soundest reading of it; say \
which if it is ambiguous).\n"
   (format "3. Commit it as one commit. The message body must contain this \
line, verbatim:\n   Review comment: %s\n" (plist-get c :url))
   (format "4. Review that commit (use the code-review skill if you have it, \
otherwise review the diff yourself) and fix what the review finds, amending \
the same commit so the URL line stays. Repeat until a review round finds \
nothing worth fixing, at most %d rounds.\n" pr-review-agent-fix-max-rounds)
   "5. Report the final commit hash, what each review round found, and \
anything left open.\n\n"
   "Do not push and do not reply on the forge."))

(defun pr-review-agent--post-instructions (c)
  "How to post a reply to comment C."
  (let ((repo (plist-get c :repo))
        (n (plist-get c :number)))
    (pcase (list (plist-get c :forge) (plist-get c :kind))
      (`(github thread)
       (format "Reply in the review thread:\n  gh api repos/%s/pulls/%s/comments/%s/replies -f body=<reply>"
               repo n (plist-get c :thread-root-id)))
      (`(github ,_)
       (format "Reply as a PR comment (quote the line you answer):\n  gh pr comment %s --repo %s --body <reply>"
               n repo))
      (_ "Post the reply with the forge's CLI (glab for GitLab), in the same discussion."))))

(defun pr-review-agent--respond-prompt (c commit)
  (concat
   "Reply to this pull-request review comment.\n\n"
   (pr-review-agent--context c)
   "\n"
   (if commit
       (format "It is addressed by commit %s. Mention it by its short hash in \
the reply. Before posting, check that the commit is on the remote PR branch \
(`git fetch` then `git branch -r --contains %s`); if it is not, tell me \
instead of posting, since reviewers cannot see it yet.\n"
               commit commit)
     "No commit goes with this reply: answer the comment itself (agree, \
disagree with the reason, or ask what is needed).\n")
   "\nWrite it in my voice: short, plain, technical, no AI attribution, no \
pleasantries. "
   (pr-review-agent--post-instructions c)))

;;;; Sending

(defun pr-review-agent-send-claude-code (dir prompt)
  "Type PROMPT into the Claude instance running in DIR.
Prompts for the instance when DIR has several."
  (require 'claude-code)
  (let* ((bufs (claude-code--find-claude-buffers-for-directory dir))
         (buf (cond ((null bufs)
                     (user-error "pr-review-agent: no Claude instance in %s (start one with C-c c c there)"
                                 (abbreviate-file-name dir)))
                    ((cdr bufs)
                     (claude-code--select-buffer-from-choices
                      (format "Claude instance for %s: " (abbreviate-file-name dir))
                      bufs t))
                    (t (car bufs)))))
    ;; Same sequence as `claude-code--do-send-command', aimed at BUF
    ;; rather than whatever instance the current buffer resolves to.
    (with-current-buffer buf
      (claude-code--term-send-string claude-code-terminal-backend prompt)
      (sit-for 0.2)
      (claude-code--term-send-string claude-code-terminal-backend (kbd "RET")))
    (display-buffer buf)
    buf))

(defun pr-review-agent--send (c prompt what)
  (let ((dir (pr-review-agent--directory (plist-get c :repo))))
    (funcall pr-review-agent-send-function dir prompt)
    (message "pr-review-agent: %s sent for %s" what (plist-get c :url))))

;;;; Commands (and embark actions: they take the comment plist)

(defun pr-review-agent--fix-commit (c)
  "Hash of the newest commit whose message contains C's URL, or nil."
  (let ((default-directory (pr-review-agent--directory (plist-get c :repo))))
    (with-temp-buffer
      (when (zerop (call-process "git" nil t nil "log" "--all" "-1" "--format=%h"
                                 "--fixed-strings" (concat "--grep=" (plist-get c :url))))
        (let ((h (string-trim (buffer-string))))
          (unless (string-empty-p h) h))))))

;;;###autoload
(defun pr-review-agent-analyze (&optional comment)
  "Ask the agent to analyze COMMENT (default: the comment at point)."
  (interactive)
  (let ((c (or comment (pr-review-agent--comment-or-error))))
    (pr-review-agent--send c (pr-review-agent--analyze-prompt c) "analysis")))

;;;###autoload
(defun pr-review-agent-fix (&optional comment)
  "Ask the agent to fix COMMENT in one commit, then review/fix to a fixpoint."
  (interactive)
  (let ((c (or comment (pr-review-agent--comment-or-error))))
    (pr-review-agent--send c (pr-review-agent--fix-prompt c) "fix")))

;;;###autoload
(defun pr-review-agent-respond (&optional comment pick)
  "Ask the agent to reply to COMMENT, mentioning the commit that fixed it.
That commit is the newest one whose message contains the comment URL.
With prefix argument PICK, read the commit instead (empty: none)."
  (interactive (list nil current-prefix-arg))
  (let* ((c (or comment (pr-review-agent--comment-or-error)))
         (found (pr-review-agent--fix-commit c))
         (commit (if pick
                     (let ((s (string-trim
                               (read-string (if found
                                                (format "Commit (default %s, - for none): " found)
                                              "Commit (empty for none): ")
                                            nil nil found))))
                       (unless (member s '("" "-")) s))
                   found)))
    (pr-review-agent--send c (pr-review-agent--respond-prompt c commit)
                           (if commit (format "reply (commit %s)" commit) "reply"))))

;;;; Embark actions: plain functions, so embark passes them the target
;;;; (the comment plist) instead of running a command at point.

(defun pr-review-agent-embark-analyze (comment)
  "Embark action: `pr-review-agent-analyze' on COMMENT."
  (pr-review-agent-analyze comment))

(defun pr-review-agent-embark-fix (comment)
  "Embark action: `pr-review-agent-fix' on COMMENT."
  (pr-review-agent-fix comment))

(defun pr-review-agent-embark-respond (comment)
  "Embark action: `pr-review-agent-respond' on COMMENT, default commit."
  (pr-review-agent-respond comment))

;;;; Keys

(defun pr-review-agent--embark-target ()
  "The pr-review comment at point, as an embark target."
  (when-let ((c (pr-review-agent--comment-at-point)))
    (let ((s (plist-get c :section)))
      ;; Section bounds are markers or integers depending on how magit
      ;; inserted them; embark wants integers.
      `(pr-review-comment ,c ,(+ 0 (oref s start)) . ,(+ 0 (oref s end))))))

(defvar-keymap pr-review-agent-map
  :doc "Agent requests on the pr-review comment at point."
  "a" #'pr-review-agent-analyze
  "f" #'pr-review-agent-fix
  "r" #'pr-review-agent-respond)

(with-eval-after-load 'pr-review
  (keymap-set pr-review-mode-map "C-c C-a" pr-review-agent-map))

(with-eval-after-load 'embark
  (defvar-keymap pr-review-agent-embark-map
    :doc "Embark actions on a pr-review comment."
    :parent embark-general-map
    "a" #'pr-review-agent-embark-analyze
    "f" #'pr-review-agent-embark-fix
    "r" #'pr-review-agent-embark-respond)

  (add-to-list 'embark-target-finders #'pr-review-agent--embark-target)
  (add-to-list 'embark-keymap-alist '(pr-review-comment . pr-review-agent-embark-map)))

(provide 'pr-review-agent)
;;; pr-review-agent.el ends here
