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
;; The draft commands below (d / l / w / s) are on `embark-act' everywhere in
;; a pr-review buffer: in the comment actions, and on a `pr-review-pr'
;; target (the PR's URL) wherever point is not on a comment.
;;
;; Draft reviews, kept off the forge until submitted.  A draft is a JSON
;; file under `pr-review-agent-draft-directory' (HOST/OWNER/REPO/N.json):
;;
;;   {"head": "<sha reviewed>", "event": "COMMENT", "body": "overall text",
;;    "threads": [{"path": "a.nix", "line": 12, "side": "RIGHT",
;;                 "startLine": 10, "startSide": "RIGHT", "body": "..."}]}
;;
;; Threads use pr-review's own pending-thread shape, so loading one just
;; adds pr-review pending comments: shown inline in the diff, edited or
;; dropped with pr-review's commands, submitted with everything else.
;;
;;   C-c C-a d   draft    ask the agent to review the PR and write the
;;                        draft; it is loaded by itself when the file appears
;;   C-c C-a l   load     load (or reload) the draft into this buffer
;;   C-c C-a w   write    save the pending comments + overall text to the
;;                        draft (also done when the buffer is killed)
;;   C-c C-a s   submit   submit, with the draft's overall text and verdict
;;                        filled in
;;
;; Any submit (this one or pr-review's own) moves the draft aside to
;; N.submitted.json, so it is not loaded again.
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
(require 'filenotify)
(require 'magit-section)
(require 'pr-review-common)

(declare-function claude-code--find-claude-buffers-for-directory
                  "claude-code")
(declare-function claude-code--find-all-claude-buffers "claude-code")
(declare-function claude-code--extract-directory-from-buffer-name
                  "claude-code")
(declare-function claude-code--select-buffer-from-choices
                  "claude-code")
(declare-function claude-code--term-send-string "claude-code")
(defvar claude-code-terminal-backend)
(defvar embark-general-map)
(defvar embark-target-finders)
(defvar embark-keymap-alist)
(defvar pr-review-mode-map)

(defgroup pr-review-agent nil
  "Send pr-review comments to a coding agent."
  :group 'tools)

(defcustom pr-review-agent-send-function
  #'pr-review-agent-send-claude-code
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

(defcustom pr-review-agent-draft-directory
  (expand-file-name "pr-review-drafts/"
                    (or (getenv "XDG_STATE_HOME") "~/.local/state"))
  "Where draft reviews live, as HOST/OWNER/REPO/NUMBER.json."
  :type 'directory)

(defvar pr-review-agent--session-directories nil
  "Checkouts chosen by hand this session, same shape as the defcustom.")

;;;; The comment at point

(defun pr-review-agent--heading (section)
  "Heading text of SECTION, trimmed."
  (string-trim
   (buffer-substring-no-properties
    (oref section start)
    (or (oref section content) (oref section end)))))

(defun pr-review-agent--anchor (section)
  "URL fragment of the comment shown by SECTION, or nil."
  (when-let* ((id
               (and (slot-exists-p section 'databaseId)
                    (oref section databaseId))))
    (if (eq pr-review--forge 'gitlab)
        (format "note_%s" id)
      (cond
       ((pr-review--review-thread-item-section-p section)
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
      (let* ((thread
              (and (pr-review--review-thread-item-section-p section)
                   (oref section parent)))
             (pr-url
              (or (alist-get 'url pr-review--pr-info)
                  (alist-get 'webUrl pr-review--pr-info)))
             (anchor (pr-review-agent--anchor section)))
        (list
         :section section
         :kind
         (cond
          (thread
           'thread)
          ((pr-review--comment-section-p section)
           'comment)
          (t
           'review))
         :forge (or pr-review--forge 'github)
         :repo
         (format "%s/%s"
                 (nth 0 pr-review--pr-path)
                 (nth 1 pr-review--pr-path))
         :number (nth 2 pr-review--pr-path)
         :pr-url pr-url
         :url
         (if anchor
             (concat pr-url "#" anchor)
           pr-url)
         :database-id (oref section databaseId)
         ;; GitHub takes replies on the thread's first comment only.
         :thread-root-id (and thread (oref (car (oref thread children)) databaseId))
         :head
         (or (alist-get 'headRefName pr-review--pr-info)
             (alist-get 'sourceBranch pr-review--pr-info))
         :base
         (or (alist-get 'baseRefName pr-review--pr-info)
             (alist-get 'targetBranch pr-review--pr-info))
         ;; "path:line - RESOLVED - OUTDATED"
         :location (and thread (pr-review-agent--heading thread))
         ;; The whole thread gives the agent the back-and-forth.
         :text
         (string-join (mapcar
                       (lambda (s)
                         (format "%s\n%s"
                                 (pr-review-agent--heading s)
                                 (string-trim (or (oref s body) ""))))
                       (if thread
                           (oref thread children)
                         (list section)))
                      "\n\n"))))))

(defun pr-review-agent--comment-or-error ()
  (or (pr-review-agent--comment-at-point)
      (user-error "pr-review-agent: point is not on a comment")))

;;;; The local checkout

(defun pr-review-agent--checkout-p (dir repo)
  "Non-nil if DIR is a git checkout with a remote naming REPO (OWNER/REPO)."
  (and dir
       (file-directory-p dir)
       (let ((default-directory dir))
         (with-temp-buffer
           (and (zerop (call-process "git" nil t nil "remote" "-v"))
                (string-match-p
                 (concat
                  "[/:]" (regexp-quote repo) "\\(?:\\.git\\)?[ \t]")
                 (buffer-string)))))))

(defun pr-review-agent--toplevel (dir)
  (let ((default-directory dir))
    (with-temp-buffer
      (when (zerop
             (call-process "git"
                           nil
                           t
                           nil
                           "rev-parse"
                           "--show-toplevel"))
        (file-name-as-directory (string-trim (buffer-string)))))))

(defun pr-review-agent--directory (repo)
  "Local checkout of REPO (OWNER/REPO)."
  (let ((dir
         (or (cdr (assoc repo pr-review-agent-repo-directories))
             (cdr (assoc repo pr-review-agent--session-directories))
             (and (pr-review-agent--checkout-p default-directory repo)
                  (pr-review-agent--toplevel default-directory))
             (and
              (fboundp 'claude-code--find-all-claude-buffers)
              (seq-find
               (lambda (d) (pr-review-agent--checkout-p d repo))
               (delete-dups
                (delq
                 nil
                 (mapcar
                  (lambda (b)
                    (claude-code--extract-directory-from-buffer-name
                     (buffer-name b)))
                  (claude-code--find-all-claude-buffers))))))
             (let ((d
                    (read-directory-name
                     (format "Local checkout of %s: " repo))))
               (unless (pr-review-agent--checkout-p d repo)
                 (user-error
                  "pr-review-agent: %s has no remote for %s"
                  d repo))
               (setq d (pr-review-agent--toplevel d))
               (push
                (cons repo d) pr-review-agent--session-directories)
               d))))
    (file-name-as-directory (expand-file-name dir))))

;;;; Prompts

(defun pr-review-agent--context (c)
  "The part of every prompt that says which comment, on which PR."
  (concat
   (format "PR: %s (%s#%s, branch %s into %s)\n"
           (plist-get c :pr-url)
           (plist-get c :repo)
           (plist-get c :number)
           (plist-get c :head)
           (plist-get c :base))
   (format "Comment: %s\n" (plist-get c :url))
   (when-let* ((loc (plist-get c :location)))
     (format "Location: %s\n" loc))
   (format "\n%s:\n\n%s\n"
           (if (eq (plist-get c :kind) 'thread)
               "Review thread"
             "Comment")
           (plist-get c :text))))

(defun pr-review-agent--branch-step (c)
  (format
   "Work on the PR branch `%s': if another branch is checked out, run \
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
   "1. "
   (pr-review-agent--branch-step c)
   "\n"
   "2. Implement what the comment asks (or the soundest reading of it; say \
which if it is ambiguous).\n"
   (format
    "3. Commit it as one commit. The message body must contain this \
line, verbatim:\n   Review comment: %s\n"
    (plist-get c :url))
   (format
    "4. Review that commit (use the code-review skill if you have it, \
otherwise review the diff yourself) and fix what the review finds, amending \
the same commit so the URL line stays. Repeat until a review round finds \
nothing worth fixing, at most %d rounds.\n"
    pr-review-agent-fix-max-rounds)
   "5. Report the final commit hash, what each review round found, and \
anything left open.\n\n"
   "Do not push and do not reply on the forge."))

(defun pr-review-agent--post-instructions (c)
  "How to post a reply to comment C."
  (let ((repo (plist-get c :repo))
        (n (plist-get c :number)))
    (pcase (list (plist-get c :forge) (plist-get c :kind))
      (`(github thread)
       (format
        "Reply in the review thread:\n  gh api repos/%s/pulls/%s/comments/%s/replies -f body=<reply>"
        repo n (plist-get c :thread-root-id)))
      (`(github ,_)
       (format
        "Reply as a PR comment (quote the line you answer):\n  gh pr comment %s --repo %s --body <reply>"
        n repo))
      (_
       "Post the reply with the forge's CLI (glab for GitLab), in the same discussion."))))

(defun pr-review-agent--respond-prompt (c commit)
  (concat
   "Reply to this pull-request review comment.\n\n"
   (pr-review-agent--context c)
   "\n"
   (if commit
       (format
        "It is addressed by commit %s. Mention it by its short hash in \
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
  (let*
      ((bufs (claude-code--find-claude-buffers-for-directory dir))
       (buf
        (cond
         ((null bufs)
          (user-error
           "pr-review-agent: no Claude instance in %s (start one with C-c c c there)"
           (abbreviate-file-name dir)))
         ((cdr bufs)
          (claude-code--select-buffer-from-choices
           (format "Claude instance for %s: "
                   (abbreviate-file-name dir))
           bufs t))
         (t
          (car bufs)))))
    ;; Same sequence as `claude-code--do-send-command', aimed at BUF
    ;; rather than whatever instance the current buffer resolves to.
    (with-current-buffer buf
      (claude-code--term-send-string
       claude-code-terminal-backend prompt)
      (sit-for 0.2)
      (claude-code--term-send-string
       claude-code-terminal-backend (kbd "RET")))
    (display-buffer buf)
    buf))

(defun pr-review-agent--send (c prompt what)
  (let ((dir (pr-review-agent--directory (plist-get c :repo))))
    (funcall pr-review-agent-send-function dir prompt)
    (message "pr-review-agent: %s sent for %s"
             what
             (plist-get c :url))))

;;;; Commands (and embark actions: they take the comment plist)

(defun pr-review-agent--fix-commit (c)
  "Hash of the newest commit whose message contains C's URL, or nil."
  (let ((default-directory
         (pr-review-agent--directory (plist-get c :repo))))
    (with-temp-buffer
      (when (zerop
             (call-process "git"
                           nil
                           t
                           nil
                           "log"
                           "--all"
                           "-1"
                           "--format=%h"
                           "--fixed-strings"
                           (concat "--grep=" (plist-get c :url))))
        (let ((h (string-trim (buffer-string))))
          (unless (string-empty-p h)
            h))))))

;;;###autoload
(defun pr-review-agent-analyze (&optional comment)
  "Ask the agent to analyze COMMENT (default: the comment at point)."
  (interactive)
  (let ((c (or comment (pr-review-agent--comment-or-error))))
    (pr-review-agent--send
     c (pr-review-agent--analyze-prompt c) "analysis")))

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
         (commit
          (if pick
              (let ((s
                     (string-trim
                      (read-string
                       (if found
                           (format "Commit (default %s, - for none): "
                                   found)
                         "Commit (empty for none): ")
                       nil nil found))))
                (unless (member s '("" "-"))
                  s))
            found)))
    (pr-review-agent--send
     c (pr-review-agent--respond-prompt c commit)
     (if commit
         (format "reply (commit %s)" commit)
       "reply"))))

;;;; Draft reviews

(defvar-local pr-review-agent--draft-threads nil
  "Pending threads that came from, or were saved to, the draft file.
A reload replaces exactly these, so it never duplicates them.")

(defvar-local pr-review-agent--draft-body nil
  "Overall review text of the draft, used by `pr-review-agent-submit-draft'.")

(defvar-local pr-review-agent--draft-event nil
  "Verdict the draft suggests (COMMENT, APPROVE, REQUEST_CHANGES).")

(defun pr-review-agent--check-github ()
  ;; GitLab pending threads have another shape (position objects).
  (unless (memq pr-review--forge '(nil github))
    (user-error
     "pr-review-agent: draft reviews are GitHub-only for now")))

(defun pr-review-agent--draft-file (&optional suffix)
  "Draft file of the PR in the current pr-review buffer."
  (expand-file-name (format "%s/%s/%s/%s%s.json"
                            pr-review--host
                            (nth 0 pr-review--pr-path)
                            (nth 1 pr-review--pr-path)
                            (nth 2 pr-review--pr-path)
                            (or suffix ""))
                    pr-review-agent-draft-directory))

(defun pr-review-agent--remove-pending (thread)
  "Drop THREAD from the pending threads and from the buffer."
  (let ((inhibit-read-only t)
        (pos (point-min)))
    (while (setq pos
                 (text-property-any
                  pos
                  (point-max)
                  'pr-review-pending-review-thread
                  thread))
      (delete-region
       pos
       (or (next-single-property-change
            pos 'pr-review-pending-review-thread)
           (point-max)))))
  (setq-local pr-review--pending-review-threads
              (delq thread pr-review--pending-review-threads)))

(defun pr-review-agent--thread-from-json (th)
  "Pending-thread alist from TH, a thread object of the draft file."
  (let ((keep '(path line side startLine startSide body)))
    (cl-loop
     for
     k
     in
     keep
     for
     v
     =
     (alist-get k th)
     when
     v
     collect
     (cons k v))))

(defun pr-review-agent-load-draft (&optional noconfirm)
  "Load this PR's draft review into the pending comments.
A draft loaded earlier is replaced, after confirmation unless NOCONFIRM."
  (interactive)
  (pr-review-agent--check-github)
  (let ((file (pr-review-agent--draft-file)))
    (unless (file-readable-p file)
      (user-error "pr-review-agent: no draft at %s"
                  (abbreviate-file-name file)))
    (let* ((draft
            (json-parse-string (with-temp-buffer
                                 (insert-file-contents file)
                                 (buffer-string))
                               :object-type 'alist
                               :array-type 'list
                               :null-object nil))
           (threads
            (mapcar
             #'pr-review-agent--thread-from-json
             (alist-get 'threads draft)))
           (head (alist-get 'head draft)))
      (when
          (and
           pr-review-agent--draft-threads
           (not noconfirm)
           (not
            (y-or-n-p
             (format
              "Replace the %d draft comments in this buffer (edits to them are lost)? "
              (length pr-review-agent--draft-threads)))))
        (user-error "pr-review-agent: draft not loaded"))
      (mapc
       #'pr-review-agent--remove-pending
       pr-review-agent--draft-threads)
      (let ((inhibit-read-only t))
        (dolist (th threads)
          ;; Same order as pr-review: newest first, reversed on submit.
          (push th pr-review--pending-review-threads)
          (pr-review--insert-in-diff-pending-review-thread
           th 'allow-fallback)))
      (set-buffer-modified-p t)
      (setq-local
       pr-review-agent--draft-threads threads
       pr-review-agent--draft-body (alist-get 'body draft)
       pr-review-agent--draft-event (alist-get 'event draft))
      (message
       "pr-review-agent: %d draft comment(s) loaded%s"
       (length threads)
       (if (and head
                (not (equal head (pr-review--current-commit-head))))
           (format
            " — WARNING: drafted against %s, the PR is now at %s"
            (substring head 0 (min 8 (length head)))
            (substring (pr-review--current-commit-head) 0 8))
         "")))))

(defun pr-review-agent-save-draft ()
  "Save the pending comments and the draft's overall text to the draft file."
  (interactive)
  (pr-review-agent--check-github)
  (let ((file (pr-review-agent--draft-file))
        (json-threads
         (mapcar
          #'pr-review-agent--thread-from-json
          (reverse pr-review--pending-review-threads))))
    (make-directory (file-name-directory file) t)
    ;; Serialize here: inside `with-temp-file' the PR's buffer-local
    ;; variables are out of reach.
    (let ((json
           (json-serialize
            `((head . ,(pr-review--current-commit-head))
              (event . ,(or pr-review-agent--draft-event "COMMENT"))
              (body . ,(or pr-review-agent--draft-body ""))
              (threads . ,(vconcat json-threads))))))
      (with-temp-file file
        (insert json)))
    ;; The file now holds every pending thread: a reload replaces them all.
    (setq-local pr-review-agent--draft-threads
                (copy-sequence pr-review--pending-review-threads))
    (message "pr-review-agent: %d comment(s) saved to %s"
             (length json-threads)
             (abbreviate-file-name file))))

(defun pr-review-agent--save-on-kill ()
  (when (and pr-review--pending-review-threads
             (memq pr-review--forge '(nil github)))
    (with-demoted-errors "pr-review-agent: draft not saved: %S"
      (pr-review-agent-save-draft))))

(defun pr-review-agent--setup-buffer ()
  (add-hook 'kill-buffer-hook #'pr-review-agent--save-on-kill nil t))

(defun pr-review-agent--archive-draft (orig-buffer &rest _)
  "After a successful submit from ORIG-BUFFER, move its draft aside."
  (when (buffer-live-p orig-buffer)
    (with-current-buffer orig-buffer
      (let ((file (pr-review-agent--draft-file)))
        (when (file-exists-p file)
          (rename-file file (pr-review-agent--draft-file ".submitted")
                       t)))
      (setq-local
       pr-review-agent--draft-threads nil
       pr-review-agent--draft-body nil
       pr-review-agent--draft-event nil))))

(defun pr-review-agent-submit-draft (event)
  "Submit the pending comments as a review with verdict EVENT.
Like `pr-review-submit-review', with the draft's overall text and
verdict filled in."
  (interactive (list
                (completing-read (format
                                  "Review action (default %s): "
                                  (or pr-review-agent--draft-event
                                      "COMMENT"))
                                 pr-review--review-actions
                                 nil 'require-match nil nil
                                 (or pr-review-agent--draft-event
                                     "COMMENT"))))
  (let ((body pr-review-agent--draft-body))
    (pr-review--open-input-buffer
     (format "Submit review %s (%s threads)."
             event
             (length pr-review--pending-review-threads))
     (when body
       (lambda ()
         (insert body)
         (goto-char (point-min))))
     (apply-partially #'pr-review--submit-review-exit-callback
                      (current-buffer)
                      event)
     'refresh-after-exit 'allow-empty)))

(defun pr-review-agent--watch-draft (buffer file)
  "Load FILE into pr-review BUFFER once the agent has written it."
  (let ((dir (file-name-directory file))
        watch
        timer)
    (make-directory dir t)
    (setq watch
          (file-notify-add-watch
           dir '(change)
           (lambda (event)
             (when (and (memq
                         (nth 1 event) '(created changed renamed))
                        (equal
                         (expand-file-name
                          (or (nth 3 event) (nth 2 event)))
                         file))
               ;; Debounce: one load after the writes settle.
               (when (timerp timer)
                 (cancel-timer timer))
               (setq timer
                     (run-with-timer
                      1 nil
                      (lambda ()
                        (when (buffer-live-p buffer)
                          (with-current-buffer buffer
                            (when (ignore-errors
                                    (pr-review-agent-load-draft
                                     'noconfirm)
                                    t)
                              (file-notify-rm-watch watch)))))))))))
    ;; Give up after a while; C-c C-a l still works.
    (run-with-timer
     3600 nil
     (lambda ()
       (ignore-errors
         (file-notify-rm-watch watch))))))

(defun pr-review-agent--draft-prompt (c file)
  (let ((n (plist-get c :number))
        (base (pr-review--current-commit-base))
        (head (pr-review--current-commit-head)))
    (concat
     (format
      "Review pull request %s (%s#%s, branch %s into %s) and write the \
review as a draft file for me to read in Emacs. Do not post anything on the \
forge, do not commit, and leave the working tree as it is.\n\n"
      (plist-get c :pr-url)
      (plist-get c :repo)
      n
      (plist-get c :head)
      (plist-get c :base))
     (format
      "The diff under review is `git diff %s...%s` (fetch with \
`git fetch origin pull/%s/head %s` if a commit is missing). Read the \
surrounding code at %s where the diff alone is not enough.\n\n"
      base head n (plist-get c :base) head)
     "Find what a careful senior reviewer would raise: bugs first, then \
design, tests, and clarity; skip nits a formatter or linter would catch. Use \
the code-review skill if you have it. Comment only where you are confident \
or can say exactly what to check.\n\n"
     (format "Write the draft, as JSON, to\n  %s\nwith this shape:\n"
             file)
     (format "  {\"head\": \"%s\",\n" head)
     "   \"event\": \"COMMENT\" | \"APPROVE\" | \"REQUEST_CHANGES\",\n"
     "   \"body\": \"overall review, markdown\",\n"
     "   \"threads\": [{\"path\": \"file\", \"line\": 12, \"side\": \"RIGHT\", \"body\": \"markdown\"}]}\n"
     "For a range, add \"startLine\" and \"startSide\" (same side as \"side\").\n"
     "Line rules (comments outside them cannot be shown or submitted): \
\"side\" is RIGHT for a line of the new version (added or context lines; \
\"line\" is its number in the new file) or LEFT for a removed line (its \
number in the old file). Every line must be inside a hunk of that diff.\n\n"
     "Write the comments in my voice: short, plain, technical, no AI \
attribution. Tell me when the file is written and how many comments it has.")))

(defun pr-review-agent-draft-review ()
  "Ask the agent to review this PR into a draft, loaded when it is written."
  (interactive)
  (unless (derived-mode-p 'pr-review-mode)
    (user-error "pr-review-agent: not in a pr-review buffer"))
  (pr-review-agent--check-github)
  (let* ((c
          (list
           :repo
           (format "%s/%s"
                   (nth 0 pr-review--pr-path)
                   (nth 1 pr-review--pr-path))
           :number (nth 2 pr-review--pr-path)
           :pr-url (alist-get 'url pr-review--pr-info)
           :url (alist-get 'url pr-review--pr-info)
           :head (alist-get 'headRefName pr-review--pr-info)
           :base (alist-get 'baseRefName pr-review--pr-info)))
         (file (pr-review-agent--draft-file)))
    (when
        (and
         (file-exists-p file)
         (not
          (y-or-n-p
           (format
            "A draft exists (%s); let the agent overwrite it (its comments here get replaced)? "
            (abbreviate-file-name file)))))
      (user-error "pr-review-agent: draft request cancelled"))
    (pr-review-agent--send
     c (pr-review-agent--draft-prompt c file) "draft review")
    (pr-review-agent--watch-draft (current-buffer) file)))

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

;; The draft commands act on the buffer's PR, whatever the target.  Run
;; through `call-interactively' from a plain function: as commands, embark
;; would type the target into their prompts (the submit verdict).

(defun pr-review-agent-embark-draft (_target)
  "Embark action: `pr-review-agent-draft-review'."
  (call-interactively #'pr-review-agent-draft-review))

(defun pr-review-agent-embark-load-draft (_target)
  "Embark action: `pr-review-agent-load-draft'."
  (call-interactively #'pr-review-agent-load-draft))

(defun pr-review-agent-embark-save-draft (_target)
  "Embark action: `pr-review-agent-save-draft'."
  (call-interactively #'pr-review-agent-save-draft))

(defun pr-review-agent-embark-submit-draft (_target)
  "Embark action: `pr-review-agent-submit-draft'."
  (call-interactively #'pr-review-agent-submit-draft))

;;;; Keys

(defun pr-review-agent--embark-target ()
  "The pr-review comment at point, as an embark target."
  (when-let* ((c (pr-review-agent--comment-at-point)))
    (let ((s (plist-get c :section)))
      ;; Section bounds are markers or integers depending on how magit
      ;; inserted them; embark wants integers.
      `(pr-review-comment
        ,c ,(+ 0 (oref s start)) . ,(+ 0 (oref s end))))))

(defun pr-review-agent--embark-pr-target ()
  "The PR of the pr-review buffer, as an embark target (its URL)."
  (when-let* (((derived-mode-p 'pr-review-mode))
              (url
               (or (alist-get 'url pr-review--pr-info)
                   (alist-get 'webUrl pr-review--pr-info))))
    (list 'pr-review-pr url)))

(defvar-keymap pr-review-agent-map
  :doc
  "Agent requests on the pr-review comment at point."
  "a"
  #'pr-review-agent-analyze
  "f"
  #'pr-review-agent-fix
  "r"
  #'pr-review-agent-respond
  "d"
  #'pr-review-agent-draft-review
  "l"
  #'pr-review-agent-load-draft
  "w"
  #'pr-review-agent-save-draft
  "s"
  #'pr-review-agent-submit-draft)

(with-eval-after-load 'pr-review
  (keymap-set pr-review-mode-map "C-c C-a" pr-review-agent-map)
  (add-hook 'pr-review-mode-hook #'pr-review-agent--setup-buffer)
  (advice-add
   'pr-review--submit-review-exit-callback
   :after #'pr-review-agent--archive-draft))

(with-eval-after-load 'embark
  (defvar-keymap pr-review-agent-embark-pr-map
    :doc "Embark actions on the PR of a pr-review buffer."
    :parent
    embark-general-map
    "d"
    #'pr-review-agent-embark-draft
    "l"
    #'pr-review-agent-embark-load-draft
    "w"
    #'pr-review-agent-embark-save-draft
    "s"
    #'pr-review-agent-embark-submit-draft)

  (defvar-keymap pr-review-agent-embark-map
    :doc "Embark actions on a pr-review comment (and on its PR)."
    :parent
    pr-review-agent-embark-pr-map
    "a"
    #'pr-review-agent-embark-analyze
    "f"
    #'pr-review-agent-embark-fix
    "r"
    #'pr-review-agent-embark-respond)

  ;; After embark's specific finders (region, URL, file…), before its
  ;; generic identifier/word ones: otherwise the word at point would come
  ;; first anywhere in a pr-review buffer, or a comment would beat the
  ;; active region.
  (dolist (finder
           '(pr-review-agent--embark-target
             pr-review-agent--embark-pr-target))
    (unless (memq finder embark-target-finders)
      (let ((tail
             (memq
              'embark-target-identifier-at-point
              embark-target-finders)))
        (if (null tail)
            (add-to-list 'embark-target-finders finder t)
          ;; Insert in place, before TAIL's head.
          (setcdr tail (cons (car tail) (cdr tail)))
          (setcar tail finder)))))
  (add-to-list
   'embark-keymap-alist
   '(pr-review-comment . pr-review-agent-embark-map))
  (add-to-list
   'embark-keymap-alist
   '(pr-review-pr . pr-review-agent-embark-pr-map)))

(provide 'pr-review-agent)
;;; pr-review-agent.el ends here
