;;; rb-website.el --- Publish rbonichon.github.io via org-publish  -*- lexical-binding: t; -*-

;; Author: Richard Bonichon
;; Keywords: hypermedia, org

;;; Commentary:

;; Publishes the rbonichon.github.io site from a tree of org sources in
;; `rb-website-root'/src-org to `rb-website-root'/docs (the GitHub Pages
;; output, kept as a git submodule pointing at the master branch).
;;
;; Layout:
;;   src-org/             ← org sources (canonical)
;;   templates/header.html, footer.html  ← preamble / postamble fragments
;;   css/, static/        ← copied as-is into docs/
;;   docs/                ← output (submodule)
;;
;; Entry point: M-x rb-website-publish (C-u for FORCE republish all).

;;; Code:

(require 'ox-publish)
(require 'ox-html)
(require 'seq)
(require 'subr-x)

(defgroup rb-website nil
  "Static site publishing for rbonichon.github.io."
  :group 'hypermedia
  :prefix "rb-website-")

(defcustom rb-website-root
  (expand-file-name "~/documents/rbonichon.github.io")
  "Root of the rbonichon.github.io working tree."
  :type 'directory)

(defun rb-website--path (relpath)
  "Absolute path under `rb-website-root'."
  (expand-file-name relpath rb-website-root))

(defun rb-website--read (relpath)
  "Read RELPATH under `rb-website-root' and return its contents as a string."
  (with-temp-buffer
    (insert-file-contents (rb-website--path relpath))
    (buffer-string)))

;;; Code snippets
;;
;; A line
;;
;;   #+SNIPPET: :file lib/syntax/lexer.rs :title "Token"
;;
;; is replaced, before export, by a foldable source block (an HTML
;; <details> titled by :title, or the file name) holding the region of
;; that file delimited by the comments
;;
;;   // snippet: Token
;;   ...
;;   // end snippet
;;
;; in any comment syntax.  Without :title, the whole file is included.
;; Snippets start unfolded; :folded t starts them folded.
;;
;; Lines between the comments
;;
;;   // hide
;;   ...
;;   // end hide
;;
;; are left out of every snippet, markers included.  They hide a part of
;; a region, such as a paragraph of a doc comment, that the post does
;; not discuss.
;;
;; The code comes from :repo, which is either
;; - a GitHub repository URL (https://github.com/OWNER/REPO), read from
;;   raw.githubusercontent.com; the block then links to the snippet's
;;   lines on GitHub;
;; - a local git repository path, read with `git show BRANCH:FILE' so
;;   uncommitted changes do not show; :branch worktree reads the file on
;;   disk instead, uncommitted changes included.
;; :repo and :branch default to the #+SNIPPET_URL: and #+SNIPPET_BRANCH:
;; keywords of the post.  :lang defaults to the file extension (see
;; `rb-website-snippet-languages').

(defcustom rb-website-snippet-languages
  '(("rs" . "rust")
    ("ml" . "ocaml")
    ("mli" . "ocaml")
    ("el" . "emacs-lisp")
    ("py" . "python")
    ("sh" . "shell"))
  "Source block language for each file extension; others use the extension."
  :type '(alist :key-type string :value-type string))

(defun rb-website--keyword (name)
  "Value of the #+NAME: keyword in the current buffer, or nil."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search t))
      (when (re-search-forward (format
                                "^[ \t]*#\\+%s:[ \t]*\\(.*?\\)[ \t]*$"
                                name)
                               nil t)
        (match-string-no-properties 1)))))

(defun rb-website--git-show (dir branch file)
  "Contents of FILE at BRANCH in the git repository DIR.
BRANCH `worktree' reads the file on disk instead, uncommitted changes
included: handy while drafting, before the code is committed."
  (with-temp-buffer
    (if (equal branch "worktree")
        (let ((path (expand-file-name file dir)))
          (unless (file-readable-p path)
            (user-error "SNIPPET: cannot read %s" path))
          (insert-file-contents path))
      (unless (zerop
               (call-process "git"
                             nil
                             t
                             nil
                             "-C"
                             (expand-file-name dir)
                             "show"
                             (format "%s:%s" branch file)))
        (user-error "SNIPPET: cannot read %s at %s in %s: %s"
                    file
                    branch
                    dir
                    (string-trim (buffer-string)))))
    (buffer-string)))

(defun rb-website--github-repo (url)
  "OWNER/REPO of the GitHub repository URL."
  (if (string-match
       "\\`https?://github\\.com/\\([^/]+/[^/]+?\\)\\(?:\\.git\\)?/?\\'"
       url)
      (match-string 1 url)
    (user-error
     "SNIPPET: %s is not a GitHub repository URL (https://github.com/OWNER/REPO)"
     url)))

(defun rb-website--github-fetch (url branch file)
  "Contents of FILE at BRANCH in the GitHub repository URL."
  (when (equal branch "worktree")
    (user-error
     "SNIPPET: :branch worktree needs a local :repo, not a URL"))
  (let ((raw
         (format "https://raw.githubusercontent.com/%s/%s/%s"
                 (rb-website--github-repo url)
                 branch
                 file)))
    (with-temp-buffer
      (unless (zerop (call-process "curl" nil t nil "-fsSL" raw))
        (user-error "SNIPPET: cannot fetch %s: %s"
                    raw
                    (string-trim (buffer-string))))
      (buffer-string))))

(defun rb-website--github-link (url branch file first last)
  "GitHub URL of lines FIRST to LAST of FILE at BRANCH in repository URL."
  (format "https://github.com/%s/blob/%s/%s%s"
          (rb-website--github-repo url) branch file
          (if first
              (format "#L%d-L%d" first last)
            "")))

(defun rb-website--snippet-marker-p (line)
  "Non-nil when LINE is a `snippet: TITLE' or `end snippet' comment."
  (string-match-p "\\(snippet:\\|end snippet\\)" line))

(defconst rb-website--hide-marker-regexp
  "\\`[ \t]*\\(?://+\\|#+\\|;+\\|--\\|(\\*\\|<!--\\)[ \t]*\\(end \\)?hide[ \t]*\\(?:\\*)\\|-->\\)?[ \t]*\\'"
  "A `hide' or `end hide' comment line; group 1 matches for `end hide'.")

(defun rb-website--remove-hidden (lines)
  "LINES without those between `hide' and `end hide' comments, markers included."
  (let (hiding kept)
    (dolist (line lines)
      (cond
       ((string-match rb-website--hide-marker-regexp line)
        (setq hiding (not (match-beginning 1))))
       ((not hiding)
        (push line kept))))
    (nreverse kept)))

(defun rb-website--snippet-region (code title file)
  "Region of CODE between the `snippet: TITLE' comment and its `end snippet'.
Return (BODY FIRST LAST): BODY without any marker line, and the 1-based
numbers of the first and last lines of the region in CODE (nil without
TITLE, where BODY is the whole CODE).  Snippets nest: each `snippet:'
comment needs its own `end snippet'."
  (let* ((lines (split-string code "\n"))
         (start
          (and title
               (format
                "snippet:[ \t]*%s[ \t]*\\(\\*)\\|-->\\)?[ \t]*$"
                (regexp-quote title))))
         (begin
          (and title
               (seq-position
                lines nil
                (lambda (line _) (string-match-p start line)))))
         (depth 1)
         body)
    (when (and title (not begin))
      (user-error "SNIPPET: no `snippet: %s' comment in %s"
                  title
                  file))
    (if (not title)
        (setq body lines)
      (catch 'done
        (dolist (line (nthcdr (1+ begin) lines))
          (cond
           ((string-match-p "end snippet" line)
            (when (zerop (setq depth (1- depth)))
              (throw 'done nil)))
           ((string-match-p "snippet:" line)
            (setq depth (1+ depth))))
          (push line body))
        (user-error "SNIPPET: no `end snippet' for `%s' in %s"
                    title
                    file))
      (setq body (nreverse body)))
    (list
     (mapconcat
      #'identity
      (rb-website--remove-hidden
       (seq-remove #'rb-website--snippet-marker-p body))
      "\n")
     (and title (+ begin 2)) (and title (+ begin 1 (length body))))))

(defun rb-website--expand-snippets (&optional _backend)
  "Replace each #+SNIPPET: line of the buffer by its source block."
  (let ((post-repo (rb-website--keyword "SNIPPET_URL"))
        (default-branch
         (or (rb-website--keyword "SNIPPET_BRANCH") "HEAD"))
        (case-fold-search t))
    (goto-char (point-min))
    (while (re-search-forward "^[ \t]*#\\+SNIPPET:[ \t]*\\(.*\\)$"
                              nil
                              t)
      (let* ((start (match-beginning 0))
             (end (match-end 0))
             (args
              (car
               (read-from-string (format "(%s)" (match-string 1)))))
             (arg
              (lambda (key)
                (let ((v (plist-get args key)))
                  (and v (format "%s" v)))))
             (file
              (or (funcall arg :file)
                  (user-error "SNIPPET: missing :file")))
             (repo
              (or (funcall arg :repo)
                  post-repo
                  (user-error
                   "SNIPPET: no :repo and no #+SNIPPET_URL:")))
             (url (and (string-match-p "\\`https?://" repo) repo))
             (branch (or (funcall arg :branch) default-branch))
             (title (funcall arg :title))
             (ext (file-name-extension file))
             (lang
              (or (funcall arg :lang)
                  (cdr (assoc ext rb-website-snippet-languages))
                  ext))
             (code
              (if url
                  (rb-website--github-fetch url branch file)
                (rb-website--git-show repo branch file)))
             (region (rb-website--snippet-region code title file))
             (body (string-trim-right (car region)))
             (link
              (and url
                   (apply #'rb-website--github-link
                          url
                          branch
                          file
                          (cdr region)))))
        ;; Reading the code clobbers the match data: replace by position.
        (delete-region start end)
        (goto-char start)
        (insert
         (format
          "#+begin_export html\n<details class=\"snippet\"%s><summary>%s%s</summary>\n#+end_export\n"
          (if (member (funcall arg :folded) '("t" "yes" "true"))
              ""
            " open")
          (org-html-encode-plain-text (or title file))
          (if link
              (format
               " <a class=\"snippet-source\" href=\"%s\">source</a>"
               (org-html-encode-plain-text link))
            ""))
         (format "#+begin_src %s\n%s\n#+end_src\n"
                 lang
                 (org-escape-code-in-string body))
         "#+begin_export html\n</details>\n#+end_export")))))

(add-hook
 'org-export-before-processing-functions
 #'rb-website--expand-snippets)

;;; Benchmark tables
;;
;;   #+BENCH: :families "pairs,contradiction" :columns ("truth table" "Truth table" "tableaux" "Lazy tableau")
;;
;; becomes the table of the medians recorded in bench/results.csv (see
;; scripts/bench_record.py) at the post's #+SNIPPET_BRANCH:, one row per
;; family and size, one column per prover (Criterion id, then heading),
;; with a caption that says how the times were taken.  The file records
;; the tree of the code it measured; the branch must still hold that code.
;; :file, :repo and :branch work as for #+SNIPPET:.

(defcustom rb-website-bench-busy-load 1.5
  "Load average above which a benchmark run counts as disturbed."
  :type 'number)

(defun rb-website--bench-time (ns)
  "NS nanoseconds, to three significant digits, in a fitting unit."
  (let* ((units '((1e9 . "s") (1e6 . "ms") (1e3 . "µs") (1 . "ns")))
         (unit (or (seq-find (lambda (u) (>= ns (car u))) units)
                   (car (last units))))
         (value (/ ns (car unit))))
    (format "%s %s"
            (cond ((>= value 100) (format "%.0f" value))
                  ((>= value 10) (format "%.1f" value))
                  (t (format "%.2f" value)))
            (cdr unit))))

(defun rb-website--median (numbers)
  "Median of the non-empty list NUMBERS."
  (let* ((sorted (sort (copy-sequence numbers) #'<))
         (n (length sorted)))
    (if (cl-oddp n)
        (nth (/ n 2) sorted)
      (/ (+ (nth (1- (/ n 2)) sorted) (nth (/ n 2) sorted)) 2.0))))

(defun rb-website--bench-field (row name)
  "The NAME column of the benchmark ROW, a string."
  (alist-get name row nil nil #'equal))

(defun rb-website--bench-rows (csv)
  "The rows of the CSV text, as alists from column names to strings."
  (let* ((lines (split-string csv "\r?\n" t))
         (header (split-string (car lines) ",")))
    (mapcar (lambda (line)
              (cl-mapcar #'cons header (split-string line ",")))
            (cdr lines))))

(defun rb-website--bench-table (rows families columns)
  "Org table of the median of ROWS per family, size and prover.
FAMILIES lists the Criterion groups in order; COLUMNS alternates a
Criterion function id and its heading."
  (let ((times (make-hash-table :test #'equal))
        (ids (cl-loop for c in columns by #'cddr collect c))
        (headings (cl-loop for c in (cdr columns) by #'cddr collect c)))
    (dolist (row rows)
      (push (string-to-number (rb-website--bench-field row "median_ns"))
            (gethash (list (rb-website--bench-field row "family")
                           (rb-website--bench-field row "prover")
                           (rb-website--bench-field row "n"))
                     times)))
    (concat
     "| Family | $n$ | " (string-join headings " | ") " |\n"
     "|-\n"
     (mapconcat
      (lambda (family)
        (let ((sizes
               (sort (seq-uniq
                      (mapcar
                       (lambda (row) (rb-website--bench-field row "n"))
                       (seq-filter
                        (lambda (row)
                          (and (equal (rb-website--bench-field row "family")
                                      family)
                               (member (rb-website--bench-field row "prover")
                                       ids)))
                        rows)))
                     :key #'string-to-number))
              (first t))
          (mapconcat
           (lambda (n)
             (prog1
                 (concat
                  "| " (if first (string-replace "-" " " family) "")
                  " | " n " | "
                  (mapconcat
                   (lambda (id)
                     (let ((runs (gethash (list family id n) times)))
                       (if runs
                           (rb-website--bench-time (rb-website--median runs))
                         "—")))
                   ids " | ")
                  " |")
               (setq first nil)))
           sizes "\n")))
      families "\n")
     "\n")))

(defun rb-website--bench-caption (rows)
  "How the times of ROWS were taken, as a sentence."
  (let* ((field (lambda (name)
                  (seq-uniq (mapcar (lambda (row)
                                      (rb-website--bench-field row name))
                                    rows))))
         (runs (length (funcall field "run")))
         (busy (seq-some
                (lambda (row)
                  (> (max (string-to-number
                           (or (rb-website--bench-field row "load_start") "0"))
                          (string-to-number
                           (or (rb-website--bench-field row "load_end") "0")))
                     rb-website-bench-busy-load))
                rows)))
    (concat
     (format "Median times of %s, on one fast core, measured %s."
             (pcase runs (1 "one run") (2 "two runs") (3 "three runs") (4 "four runs") (5 "five runs") (_ (format "%d runs" runs)))
             (string-join (funcall field "date") " and "))
     (if busy
         " Other programs were busy during some runs; the median of the runs leaves out the times they slowed down."
       ""))))

(defun rb-website--expand-benches (&optional _backend)
  "Replace each #+BENCH: line of the buffer by its table."
  (let ((post-repo (rb-website--keyword "SNIPPET_URL"))
        (default-branch (or (rb-website--keyword "SNIPPET_BRANCH") "HEAD"))
        (case-fold-search t))
    (goto-char (point-min))
    (while (re-search-forward "^[ \t]*#\\+BENCH:[ \t]*\\(.*\\)$" nil t)
      (let* ((start (match-beginning 0))
             (end (match-end 0))
             (args (car (read-from-string (format "(%s)" (match-string 1)))))
             (file (or (plist-get args :file) "bench/results.csv"))
             (repo (or (plist-get args :repo) post-repo
                       (user-error "BENCH: no :repo and no #+SNIPPET_URL:")))
             (branch (or (plist-get args :branch) default-branch))
             (rows (rb-website--bench-rows
                    (rb-website--git-show repo branch file)))
             (tree (rb-website--bench-field (car rows) "tree"))
             (families
              (if (plist-get args :families)
                  (split-string (plist-get args :families) "," t "[ \t]+")
                (seq-uniq (mapcar (lambda (row)
                                    (rb-website--bench-field row "family"))
                                  rows))))
             (columns (or (plist-get args :columns)
                          (user-error "BENCH: missing :columns"))))
        (unless (or (equal branch "worktree")
                    (zerop (call-process
                            "git" nil nil nil "-C" (expand-file-name repo)
                            "diff" "--quiet" tree branch
                            "--" "." ":(exclude)bench")))
          (user-error
           "BENCH: %s at %s measured other code than the branch holds: rerun scripts/bench_record.py"
           file branch))
        (delete-region start end)
        (goto-char start)
        (insert "#+caption: " (rb-website--bench-caption rows) "\n"
                "#+attr_html: :class syntax-table\n"
                (string-trim-right
                 (rb-website--bench-table rows families columns)))))))

(add-hook
 'org-export-before-processing-functions
 #'rb-website--expand-benches)

;;; Sidenotes
;;
;; Each footnote is exported twice: as the usual reference and entry in
;; the footnotes section, and as a Tufte sidenote next to the reference.
;; site.css shows the sidenotes when the screen leaves room for a margin,
;; and the footnotes section otherwise.

(defun rb-website--footnote-reference (reference contents info)
  "Org footnote REFERENCE, followed by its definition as a sidenote."
  (concat
   (org-html-footnote-reference reference contents info)
   (when (org-export-footnote-first-reference-p reference info)
     (let ((text
            (org-trim
             (org-export-data
              (org-export-get-footnote-definition reference info)
              info))))
       (format
        "<span class=\"sidenote-number\"></span><span class=\"sidenote\">%s</span>"
        ;; A sidenote sits inside a paragraph: drop the <p> wrappers.
        (replace-regexp-in-string "</?p\\(?: [^>]*\\)?>" "" text))))))

(defun rb-website--link (link contents info)
  "Org LINK, keeping site-absolute links ([[/teaching/]]) site-absolute.
Org exports them as file:///…, which resolves nowhere once published."
  (replace-regexp-in-string
   "\\(href\\|src\\)=\"file:///"
   "\\1=\"/"
   (org-html-link link contents info)))

(org-export-define-derived-backend
 'rb-html 'html
 :translate-alist
 '((footnote-reference . rb-website--footnote-reference)
   (inner-template
    . rb-website--inner-template)
   (link . rb-website--link)))

(defun rb-website--publish-to-html (plist filename pub-dir)
  "Publish FILENAME to PUB-DIR with the `rb-html' backend."
  (org-publish-org-to 'rb-html filename ".html" plist pub-dir))

(defcustom rb-website-mathjax-scale 0.9
  "MathJax scale on the site.
MathJax's TeX font runs larger than et-book at the same size: 0.9 makes
an inline \\(P\\) as tall as the P of the text around it."
  :type 'number)

(defun rb-website--mathjax-options ()
  "`org-html-mathjax-options' with the scale set to `rb-website-mathjax-scale'."
  (cons
   (list 'scale rb-website-mathjax-scale)
   (assq-delete-all 'scale (copy-tree org-html-mathjax-options))))

(defun rb-website--html-head ()
  "Stylesheet links injected inside <head>.

Absolute paths so they resolve at the site root regardless of the page
depth (e.g. /teaching/2021-asi36.html)."
  (concat
   "<link rel=\"stylesheet\" href=\"/css/tufte.css\"/>\n"
   "<link rel=\"stylesheet\" href=\"/css/site.css\"/>\n"
   ;; Syntax highlighting happens in the browser, with highlight.js.
   "<link rel=\"stylesheet\" href=\"/css/hljs/github.min.css\""
   " media=\"(prefers-color-scheme: light)\"/>\n"
   "<link rel=\"stylesheet\" href=\"/css/hljs/github-dark.min.css\""
   " media=\"(prefers-color-scheme: dark)\"/>\n"
   "<script defer src=\"/js/highlight.min.js\"></script>\n"
   "<script defer src=\"/js/highlight-languages.min.js\"></script>\n"
   "<script defer src=\"/js/highlight-init.js\"></script>\n"
   "<link rel=\"alternate\" type=\"application/atom+xml\""
   " title=\"Writing\" href=\"/feed.xml\"/>"))

;;; Bibliography
;;
;; data/biblio.yml is the single source of the publication list.
;; `rb-website-biblio' turns it into src-org/biblio.org (the Publications
;; page, also included by src-org/resume.org); the Typst CV in
;; ~/code/typst reads the YAML directly.  Publishing regenerates the org
;; file whenever the YAML is newer.

(defcustom rb-website-biblio-yaml "data/biblio.yml"
  "Bibliography source, relative to `rb-website-root'."
  :type 'string)

(defcustom rb-website-biblio-org "src-org/biblio.org"
  "Generated publication list, relative to `rb-website-root'."
  :type 'string)

;; Exactly 4 lines: src-org/resume.org includes biblio.org from line 5
;; (#+INCLUDE: "./biblio.org" :lines "5-").
(defconst rb-website--biblio-header
  "#+title: Publications

# GENERATED from data/biblio.yml by `rb-website-biblio': edit the YAML, not this file.
")

(declare-function yaml-parse-string "yaml")

(defun rb-website--biblio-clean (value)
  "VALUE as a string with whitespace runs collapsed."
  (string-join (split-string (format "%s" value)) " "))

(defun rb-website--biblio-initials (given)
  "Initials of GIVEN: \"Marie-Laure\" → \"M.-L.\", \"Todd R.\" → \"T. R.\"."
  (mapconcat (lambda (word)
               (mapconcat (lambda (part)
                            (concat (substring part 0 1) "."))
                          (split-string word "-" t)
                          "-"))
             (split-string (rb-website--biblio-clean given))
             " "))

(defun rb-website--biblio-authors (ref)
  "Author list of REF, without a trailing period."
  (string-remove-suffix
   "."
   (mapconcat (lambda (a)
                (concat
                 (rb-website--biblio-initials (alist-get 'given a))
                 " "
                 (rb-website--biblio-clean (alist-get 'family a))))
              (alist-get 'author ref)
              ", ")))

(defun rb-website--biblio-venue (ref)
  "Venue, year, award, series and pages of REF."
  (let-alist
   ref
   (concat
    (if (equal .type "article-journal")
        (concat
         "*" (rb-website--biblio-clean .venue) "*"
         (when .volume
           (concat " " (rb-website--biblio-clean .volume)))
         (when (and .volume .issue)
           (format "(%s)" (rb-website--biblio-clean .issue))))
      (format "*%s %s*"
              (rb-website--biblio-clean .venue)
              (rb-website--biblio-clean .year)))
    (when .note
      (concat " — " (rb-website--biblio-clean .note)))
    (when .series
      (concat ", " (rb-website--biblio-clean .series)))
    (when .page
      (concat
       ", p. "
       (string-replace "-" "–" (rb-website--biblio-clean .page)))))))

(defun rb-website--biblio-links (ref)
  "pdf · slides · arxiv · doi links of REF."
  (let-alist
   ref
   (string-join (delq
                 nil
                 (list
                  (when .paper
                    (format "[[./papers/%s][pdf]]"
                            (rb-website--biblio-clean .paper)))
                  (when .slides
                    (format "[[./slides/%s][slides]]"
                            (rb-website--biblio-clean .slides)))
                  (when .URL
                    (format "[[%s][%s]]"
                            (rb-website--biblio-clean .URL)
                            (if (string-match-p "arxiv\\.org" .URL)
                                "arxiv"
                              "link")))
                  (when .DOI
                    (format "[[https://doi.org/%s][doi]]"
                            (downcase
                             (rb-website--biblio-clean .DOI))))))
                " · ")))

(defun rb-website--biblio-entry (ref)
  "Org list item for REF: title, authors, then venue and links, one per
line as in the Typst CV.  No filling: it would split links and emphasis
markers.  The venue line is wrapped in .pub-venue for site.css, with
spaces inside the span: org emphasis cannot touch an @@ snippet."
  (let ((links (rb-website--biblio-links ref)))
    (format
     "- /%s/ \\\\\n  %s \\\\\n  @@html:<span class=\"pub-venue\">@@ %s%s @@html:</span>@@"
     (rb-website--biblio-clean (alist-get 'title ref))
     (rb-website--biblio-authors ref)
     (rb-website--biblio-venue ref)
     (if (string-empty-p links)
         ""
       (concat " · " links)))))

(defun rb-website--biblio-year (ref)
  "Publication year of REF as a number."
  (let ((year (alist-get 'year ref)))
    (if (numberp year)
        year
      (string-to-number year))))

;;;###autoload
(defun rb-website-biblio (&optional force)
  "Generate `rb-website-biblio-org' from `rb-website-biblio-yaml'.
Does nothing when the org file is newer than the YAML, unless FORCE."
  (interactive "P")
  (require 'yaml)
  (let ((src (rb-website--path rb-website-biblio-yaml))
        (dst (rb-website--path rb-website-biblio-org)))
    (when (or force (file-newer-than-file-p src dst))
      (let* ((refs
              (alist-get
               'references
               (yaml-parse-string
                (rb-website--read rb-website-biblio-yaml)
                :object-type 'alist
                :sequence-type 'list)))
             ;; Stable sort: keeps the YAML order within a year.
             (refs
              (sort refs :key #'rb-website--biblio-year :reverse t))
             (years (seq-group-by #'rb-website--biblio-year refs)))
        (with-temp-file dst
          (insert rb-website--biblio-header)
          (dolist (year (sort (mapcar #'car years) #'>))
            (insert
             (format "\n* %d\n\n" year)
             (mapconcat
              #'rb-website--biblio-entry (alist-get year years)
              "\n\n")
             "\n")))
        (message "Generated %s" dst)))))

;;; Blog
;;
;; Every org file under src-org/posts is a post.  `rb-website-blog' reads
;; their #+title:, #+date: and #+filetags: keywords and writes, in that
;; directory, index.org (the blog roll, by year, newest first) and
;; tags.org (one section per tag, anchored at #TAG).  Posts sharing a
;; #+series: keyword show as one entry of the roll, their parts ordered
;; by #+series_part:, and each part links to its neighbours in the same
;; directory.  The preview does the same for drafts/.
;;
;; org-publish only republishes changed files: after adding a part to a
;; series, force a republish so the previous part links to it.

(defconst rb-website--blog-generated '("index.org" "tags.org")
  "Files `rb-website-blog' writes in a posts directory.")

(defun rb-website--post (file dir)
  "Metadata of the post FILE, with its :path relative to DIR."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((date (rb-website--keyword "date"))
          (part (rb-website--keyword "series_part")))
      (list
       :path (file-relative-name file dir)
       :title (or (rb-website--keyword "title") (file-name-base file))
       :date
       (and date
            (string-match
             "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" date)
            (match-string 0 date))
       :tags
       (split-string (or (rb-website--keyword "filetags") "") ":" t)
       :series (rb-website--keyword "series")
       :part (and part (string-to-number part))))))

(defun rb-website--posts (dir)
  "Metadata of the posts under DIR, except the generated pages."
  (and (file-directory-p dir)
       (mapcar
        (lambda (file) (rb-website--post file dir))
        (seq-remove
         (lambda (file)
           (member
            (file-relative-name file dir) rb-website--blog-generated))
         (directory-files-recursively dir "\\.org\\'")))))

(defun rb-website--blog-items (posts)
  "Entries of the roll: POSTS, each series folded into one entry.
A series entry has the :title of the series, the latest :date and all
the :tags of its :parts."
  (let (items
        series)
    (dolist (post posts)
      (if-let* ((name (plist-get post :series)))
          (push post (alist-get name series nil nil #'equal))
        (push post items)))
    (dolist (s series)
      (let ((parts
             (sort
              (cdr s)
              :key (lambda (p) (or (plist-get p :part) 0)))))
        (push (list
               :title (car s)
               :date
               (car
                (sort (delq
                       nil
                       (mapcar
                        (lambda (p) (plist-get p :date)) parts))
                      :reverse t))
               :tags
               (seq-uniq
                (mapcan
                 (lambda (p)
                   (copy-sequence (plist-get p :tags)))
                 parts))
               :parts parts)
              items)))
    ;; Undated drafts first, then newest first.
    (sort items
          :key (lambda (item) (or (plist-get item :date) "9999"))
          :reverse t)))

(defun rb-website--blog-link (post)
  "Org link to POST, titled."
  (format "[[file:%s][%s]]"
          (plist-get post :path)
          (plist-get post :title)))

(defun rb-website--blog-entry (item)
  "Org list item for the roll ITEM: date, title, tags, then the parts of
a series.  Same @@ snippet spacing as `rb-website--biblio-entry'."
  (let ((tags
         (mapconcat (lambda (tag)
                      (format "[[file:tags.org::#%s][%s]]" tag tag))
                    (plist-get item :tags)
                    " · "))
        (parts (plist-get item :parts)))
    (concat
     (format
      "- @@html:<span class=\"post-date\">@@ %s @@html:</span>@@ %s"
      (or (plist-get item :date) "undated")
      (if parts
          (format "/%s/" (plist-get item :title))
        (rb-website--blog-link item)))
     (if (string-empty-p tags)
         ""
       (format
        " \\\\\n  @@html:<span class=\"post-tags\">@@ %s @@html:</span>@@"
        tags))
     (mapconcat (lambda (part)
                  (format "\n  %d. [@%d] %s"
                          (plist-get part :part)
                          (plist-get part :part)
                          (rb-website--blog-link part)))
                parts
                ""))))

(defun rb-website--blog-page (title sections)
  "Org page TITLE with SECTIONS, a list of (HEADING CUSTOM-ID ITEMS)."
  (concat
   (format "#+title: %s\n\n" title)
   "# GENERATED by `rb-website-blog' from the posts of this directory: edit them, not this file.\n"
   (mapconcat (lambda (section)
                (pcase-let ((`(,heading ,id ,items) section))
                  (concat
                   (format "\n* %s\n" heading)
                   (if id
                       (format ":PROPERTIES:\n:CUSTOM_ID: %s\n:END:\n"
                               id)
                     "")
                   "\n"
                   (mapconcat #'rb-website--blog-entry items "\n")
                   "\n")))
              sections
              "")))

(defun rb-website--write-if-changed (file contents)
  "Write CONTENTS to FILE unless it already holds them.
Leaves the timestamp alone otherwise: org-publish does not republish
the file, and the watchers do not loop on it."
  (unless (and (file-exists-p file)
               (equal
                contents
                (with-temp-buffer
                  (insert-file-contents file)
                  (buffer-string))))
    (with-temp-file file
      (insert contents))
    (message "Generated %s" file)))

;;;###autoload
(defun rb-website-blog (dir title &optional drafts)
  "Write the blog roll TITLE and the tags page of the posts under DIR.
DIR is relative to `rb-website-root'.  Every post needs a #+date:,
unless DRAFTS.  Return non-nil when DIR has posts."
  (let* ((root (rb-website--path dir))
         (posts (rb-website--posts root)))
    (when posts
      (unless drafts
        (dolist (post posts)
          (unless (plist-get post :date)
            (user-error "%s: no #+date:"
                        (expand-file-name (plist-get post :path)
                                          root)))))
      (let* ((items (rb-website--blog-items posts))
             (year
              (lambda (item)
                (let ((date (plist-get item :date)))
                  (if date
                      (substring date 0 4)
                    "Undated"))))
             (tags
              (sort
               (seq-uniq
                (mapcan
                 (lambda (item)
                   (copy-sequence (plist-get item :tags)))
                 items)))))
        (rb-website--write-if-changed
         (expand-file-name "index.org" root)
         (rb-website--blog-page
          title
          (mapcar
           (lambda (group) (list (car group) nil (cdr group)))
           (seq-group-by year items))))
        (rb-website--write-if-changed
         (expand-file-name "tags.org" root)
         (rb-website--blog-page
          "Tags"
          (mapcar
           (lambda (tag)
             (list
              tag tag
              (seq-filter
               (lambda (item) (member tag (plist-get item :tags)))
               items)))
           tags)))))
    posts))

;;; Home page
;;
;; src-org/index.org is generated: a link to the About page, then the
;; latest posts one by one (series parts included), newest first.

(defconst rb-website-home-posts 5
  "How many posts the home page lists.")

(defun rb-website-home (dir)
  "Write src-org/index.org: who I am, then the latest posts under DIR.
DIR is relative to `rb-website-root' and to src-org, where index.org
links from."
  (let* ((posts
          (seq-filter (lambda (p) (plist-get p :date))
                      (rb-website--posts (rb-website--path dir))))
         ;; A series sorts at its newest date, its parts by number: the
         ;; last part comes first, whatever the dates of the others.
         (series-date
          (lambda (p)
            (if-let* ((name (plist-get p :series)))
                (car (sort (mapcar
                            (lambda (q) (plist-get q :date))
                            (seq-filter
                             (lambda (q)
                               (equal name (plist-get q :series)))
                             posts))
                           :reverse t))
              (plist-get p :date))))
         (latest
          (seq-take
           (sort posts
                 :key (lambda (p)
                        (format "%s %06d"
                                (funcall series-date p)
                                (or (plist-get p :part) 0)))
                 :reverse t)
           rb-website-home-posts))
         (url (file-relative-name dir "src-org")))
    (rb-website--write-if-changed
     (rb-website--path "src-org/index.org")
     (concat
      "#+title: Richard Bonichon\n\n"
      "# GENERATED by `rb-website-home' from the posts: edit them, or rb-website.el, not this file.\n\n"
      "Software engineer, formal methods and functional programming. "
      "[[file:about.org][Who I am]].\n"
      (if latest
          (concat
           "\n* Latest posts\n\n"
           (mapconcat
            (lambda (p)
              (let* ((posted (plist-get p :date))
                     (git (rb-website--git-date
                           (expand-file-name (plist-get p :path)
                                             (rb-website--path dir))))
                     (series (plist-get p :series))
                     ;; Last changed: the last commit of the post, or
                     ;; its #+date: when it has no later commit.
                     (notes
                      (delq nil
                            (list
                             (and series
                                  (format "/%s/, part %d" series
                                          (or (plist-get p :part) 0)))
                             (format "last updated %s"
                                     (if (and git (string< posted git))
                                         git
                                       posted))
                             (and (plist-get p :tags)
                                  (mapconcat
                                   (lambda (tag)
                                     (format "[[file:%s/tags.org::#%s][%s]]"
                                             url tag tag))
                                   (plist-get p :tags)
                                   " · "))))))
                (concat
                 (format
                  "- @@html:<span class=\"post-date\">@@ %s @@html:</span>@@ [[file:%s/%s][%s]]"
                  posted url (plist-get p :path) (plist-get p :title))
                 (format
                  " \\\\\n  @@html:<span class=\"post-tags\">@@ %s @@html:</span>@@"
                  (string-join notes " · ")))))
            latest "\n")
           (format "\n\n[[file:%s/index.org][All posts]]\n" url))
        "")))))

(defun rb-website--series-nav (file)
  "Links to the previous and next parts of the series of the post FILE,
among the posts of its directory, as HTML; nil outside a series."
  (let* ((dir (file-name-directory file))
         (post (rb-website--post file dir))
         (series (plist-get post :series))
         (part (plist-get post :part)))
    (when (and series part)
      (let* ((siblings
              (sort (seq-filter
                     (lambda (p)
                       (and (equal (plist-get p :series) series)
                            (plist-get p :part)))
                     (mapcar
                      (lambda (f) (rb-website--post f dir))
                      (directory-files dir t "\\.org\\'")))
                    :key (lambda (p) (plist-get p :part))))
             (prev
              (car
               (last
                (seq-filter
                 (lambda (p)
                   (< (plist-get p :part) part))
                 siblings))))
             (next
              (seq-find
               (lambda (p) (> (plist-get p :part) part)) siblings))
             (link
              (lambda (class arrow p)
                (format "<a class=\"%s\" href=\"%s.html\">%s</a>"
                        class
                        (file-name-sans-extension (plist-get p :path))
                        (org-html-encode-plain-text
                         (format (if (equal arrow "←")
                                     "← Part %d: %s"
                                   "Part %d: %s →")
                                 (plist-get p :part)
                                 (plist-get p :title)))))))
        (when (or prev next)
          (concat
           "<nav class=\"series-nav\">"
           (and prev (funcall link "series-prev" "←" prev))
           (and next (funcall link "series-next" "→" next))
           "</nav>\n"))))))

(defun rb-website--git-date (file)
  "Date, YYYY-MM-DD, of the last commit that changed FILE; nil if none."
  (let* ((default-directory (file-name-directory file))
         (date
          (string-trim
           (with-output-to-string
             (with-current-buffer standard-output
               (ignore-errors
                 (process-file "git" nil t nil "log" "-1" "--format=%cs"
                               "--follow" "--"
                               (file-name-nondirectory file))))))))
    (and (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'" date)
         date)))

(defun rb-website--post-dates (file)
  "The dates of the post FILE as HTML: its #+date:, and the date of its
last commit when that is later; nil when it has neither."
  (let* ((published
          (plist-get (rb-website--post file (file-name-directory file))
                     :date))
         (updated (rb-website--git-date file))
         (later (and updated (or (null published)
                                 (string< published updated))
                     updated)))
    (when (or published later)
      (concat
       "<p class=\"post-dates\">"
       (and published
            (format "<time datetime=\"%s\">%s</time>" published published))
       (and published later " · ")
       (and later
            (format "last updated <time datetime=\"%s\">%s</time>"
                    later later))
       "</p>\n"))))

(defun rb-website--inner-template (contents info)
  "Document body CONTENTS, after the dates of the post and followed by
its series links."
  (let ((file (plist-get info :input-file)))
    (org-html-inner-template
     (concat
      (and file
           (string-match-p "/\\(src-org/posts\\|drafts\\)/" file)
           (not (member (file-name-nondirectory file)
                        rb-website--blog-generated))
           (rb-website--post-dates file))
      contents
      (and file (rb-website--series-nav file)))
     info)))

(defun rb-website--header (blog-url)
  "templates/header.html, with a Writing entry to BLOG-URL when non-nil."
  (replace-regexp-in-string
   "[ \t]*<!-- writing -->\n"
   (if blog-url
       (format "    <li><a href=\"%s\">Writing</a></li>\n" blog-url)
     "")
   (rb-website--read "templates/header.html")
   t
   t))

;;; Feed
;;
;; An Atom feed of the posts, written next to the site at feed.xml, and
;; at index.xml, where the old Hugo site kept its RSS feed, so that its
;; subscribers get the new posts.

(defcustom rb-website-url "https://rbonichon.github.io"
  "Address of the published site, without a trailing slash."
  :type 'string)

(defconst rb-website--feed-files '("feed.xml" "index.xml")
  "Files, under the publishing directory, that receive the Atom feed.")

(defun rb-website--xml (text)
  "TEXT escaped for XML."
  (replace-regexp-in-string
   "[&<>\"]"
   (lambda (c)
     (pcase c
       ("&" "&amp;") ("<" "&lt;") (">" "&gt;") ("\"" "&quot;")))
   (or text "")
   t t))

(defun rb-website--feed-entry (file dir)
  "Metadata of the post FILE under DIR for the feed, or nil if undated."
  (let* ((post (rb-website--post file dir))
         (date (plist-get post :date))
         (git (rb-website--git-date file))
         (subtitle
          (with-temp-buffer
            (insert-file-contents file)
            (rb-website--keyword "subtitle"))))
    (when date
      (append
       (list :subtitle subtitle
             :updated (if (and git (string< date git)) git date)
             :url (format "%s/posts/%s.html" rb-website-url
                          (file-name-sans-extension
                           (plist-get post :path))))
       post))))

(defun rb-website--feed (dir)
  "The Atom feed of the posts under DIR, as a string."
  (let* ((root (rb-website--path dir))
         (entries
          (sort
           (delq nil
                 (mapcar
                  (lambda (file) (rb-website--feed-entry file root))
                  (seq-remove
                   (lambda (file)
                     (member (file-relative-name file root)
                             rb-website--blog-generated))
                   (directory-files-recursively root "\\.org\\'"))))
           :key (lambda (e) (list (plist-get e :date)
                                  (or (plist-get e :part) 0)))
           :reverse t))
         (stamp (lambda (day) (concat day "T00:00:00Z")))
         (latest
          (car (sort (mapcar (lambda (e) (plist-get e :updated)) entries)
                     :reverse t))))
    (concat
     "<?xml version=\"1.0\" encoding=\"utf-8\"?>\n"
     "<feed xmlns=\"http://www.w3.org/2005/Atom\">\n"
     "  <title>Richard Bonichon: Writing</title>\n"
     (format "  <link href=\"%s/posts/\"/>\n" rb-website-url)
     (format "  <link rel=\"self\" href=\"%s/feed.xml\"/>\n" rb-website-url)
     (format "  <id>%s/posts/</id>\n" rb-website-url)
     (format "  <updated>%s</updated>\n" (funcall stamp (or latest "1970-01-01")))
     "  <author><name>Richard Bonichon</name></author>\n"
     (mapconcat
      (lambda (e)
        (let ((title (rb-website--xml (plist-get e :title)))
              (subtitle (plist-get e :subtitle)))
          (concat
           "  <entry>\n"
           (format "    <title>%s</title>\n"
                   (if subtitle
                       (format "%s: %s" (rb-website--xml subtitle) title)
                     title))
           (format "    <link href=\"%s\"/>\n" (plist-get e :url))
           (format "    <id>%s</id>\n" (plist-get e :url))
           (format "    <published>%s</published>\n"
                   (funcall stamp (plist-get e :date)))
           (format "    <updated>%s</updated>\n"
                   (funcall stamp (plist-get e :updated)))
           (mapconcat
            (lambda (tag)
              (format "    <category term=\"%s\"/>\n" (rb-website--xml tag)))
            (plist-get e :tags)
            "")
           "  </entry>\n")))
      entries
      "")
     "</feed>\n")))

(defun rb-website--write-feed (pubdir)
  "Write the Atom feed of src-org/posts into each of
`rb-website--feed-files' under PUBDIR."
  (let ((feed (rb-website--feed "src-org/posts")))
    (dolist (name rb-website--feed-files)
      (rb-website--write-if-changed
       (expand-file-name name (rb-website--path pubdir)) feed))))

;;; Citations
;;
;; Posts cite with org-cite and `rb-website-bibliography' (BibTeX):
;;
;;   [cite/t:@robinson1965]   Robinson (1965)
;;   [cite/na:@robinson1965]  (1965), when the sentence names the authors
;;   [cite:@robinson1965]     (Robinson, 1965)
;;   [cite/t:@harrison2009 §2.8]   Harrison (2009, §2.8)
;;   - [cite/r:@robinson1965] Resolution, and subsumption.
;;
;; The last style, in a post's References list, writes the whole entry,
;; with the anchor the others link to; the item's own text follows it.
;; Entries use author or editor, title, year, url or doi, and
;; howpublished, an Org string for everything after the title.

(require 'oc)
(require 'bibtex)

(defcustom rb-website-bibliography "bib/prop-atp.bib"
  "BibTeX file of the works the posts cite, relative to the site root."
  :type 'string)

(defvar rb-website--bib-cache nil
  "(MTIME . TABLE) of the parsed `rb-website-bibliography'.")

(defun rb-website--bib-clean (value)
  "VALUE of a BibTeX field without its braces, quotes and line breaks."
  (string-trim
   (replace-regexp-in-string
    "[{}]" ""
    (replace-regexp-in-string
     "[ \t\n]+" " "
     (if (string-match "\\`\"\\(.*\\)\"\\'" value)
         (match-string 1 value)
       value)))))

(defun rb-website--bib ()
  "Hash table from citation keys to alists of their fields."
  (let* ((file (rb-website--path rb-website-bibliography))
         (mtime (file-attribute-modification-time (file-attributes file))))
    (unless (equal mtime (car rb-website--bib-cache))
      (let ((table (make-hash-table :test #'equal)))
        (with-temp-buffer
          (insert-file-contents file)
          (bibtex-mode)
          (bibtex-set-dialect 'BibTeX t)
          (bibtex-map-entries
           (lambda (key _beg _end)
             (puthash key
                      (mapcar (lambda (field)
                                (cons (downcase (car field))
                                      (rb-website--bib-clean (cdr field))))
                              (bibtex-parse-entry))
                      table))))
        (setq rb-website--bib-cache (cons mtime table))))
    (cdr rb-website--bib-cache)))

(defun rb-website--bib-entry (key)
  "Fields of the work KEY, or an error naming it."
  (or (gethash key (rb-website--bib))
      (user-error "CITE: no %s in %s" key rb-website-bibliography)))

(defun rb-website--bib-names (entry)
  "Names of ENTRY's authors, or editors, as (FULL . LAST) pairs."
  (mapcar
   (lambda (name)
     (pcase (split-string name ", ")
       (`(,last ,jr ,first) (cons (format "%s %s, %s" first last jr) last))
       (`(,last ,first) (cons (format "%s %s" first last) last))
       (`(,full) (cons full (car (last (split-string full " ")))))))
   (split-string (or (alist-get "author" entry nil nil #'equal)
                     (alist-get "editor" entry nil nil #'equal)
                     "")
                 " and " t)))

(defun rb-website--bib-join (names)
  "NAMES as \"A\", \"A and B\" or \"A, B and C\"."
  (if (cdr names)
      (concat (string-join (butlast names) ", ") " and " (car (last names)))
    (car names)))

(defun rb-website--cite-authors (entry)
  "Last names of ENTRY's authors, for a citation: up to two, else et al."
  (let ((lasts (mapcar #'cdr (rb-website--bib-names entry))))
    (if (cddr lasts)
        (concat (car lasts) " et al.")
      (rb-website--bib-join lasts))))

(defun rb-website--cite-anchor (key)
  "HTML id of the References entry of KEY."
  (concat "ref-" key))

(defun rb-website--cite-link (key text)
  "Org markup for TEXT linking to KEY's References entry."
  (format "@@html:<a class=\"cite\" href=\"#%s\">@@%s@@html:</a>@@"
          (rb-website--cite-anchor key) text))

(defun rb-website--bib-reference (key)
  "Org markup of KEY's References entry, its anchor first."
  (let* ((entry (rb-website--bib-entry key))
         (field (lambda (name) (alist-get name entry nil nil #'equal)))
         (url (or (funcall field "url")
                  (and (funcall field "doi")
                       (concat "https://doi.org/" (funcall field "doi")))))
         (title (format "/%s/" (funcall field "title")))
         (editors (and (not (funcall field "author")) (funcall field "editor")))
         (names (mapcar #'car (rb-website--bib-names entry))))
    (concat
     (format "@@html:<span id=\"%s\"></span>@@" (rb-website--cite-anchor key))
     (rb-website--bib-join names)
     (cond ((not editors) "")
           ((cdr names) " (eds.)")
           (t " (ed.)"))
     ", "
     (if url (format "[[%s][%s]]" url title) title)
     (if-let* ((rest (funcall field "howpublished"))) (concat ", " rest) "")
     ".")))

(defun rb-website--cite-reference (reference style)
  "Org markup of one REFERENCE of a citation, in citation STYLE."
  (let* ((key (org-element-property :key reference))
         (entry (rb-website--bib-entry key))
         (year (alist-get "year" entry nil nil #'equal))
         (suffix (string-trim
                  (org-element-interpret-data
                   (org-element-property :suffix reference))))
         (when (concat year (if (string-empty-p suffix) "" (concat ", " suffix)))))
    (pcase style
      ((or "r" "reference") (rb-website--bib-reference key))
      ((or "t" "text")
       (concat (rb-website--cite-authors entry) " "
               (rb-website--cite-link key (format "(%s)" when))))
      ((or "na" "noauthor")
       (rb-website--cite-link key (format "(%s)" when)))
      (_ (rb-website--cite-link
          key (format "(%s, %s)" (rb-website--cite-authors entry) when))))))

(defun rb-website--export-citation (citation style _backend _info)
  "Org objects for CITATION in STYLE, a (STYLE . VARIANT) pair."
  (let ((style (or (car style) "p")))
    (unless (member style '("n" "nocite"))
      (org-cite-parse-objects
       (mapconcat (lambda (reference)
                    (rb-website--cite-reference reference style))
                  (org-cite-get-references citation)
                  "; ")))))

(org-cite-register-processor 'rb
  :export-citation #'rb-website--export-citation
  :cite-styles
  '((("text" "t")) (("noauthor" "na")) (("reference" "r"))
    (("nocite" "n")) (("nil" "p"))))

(setq org-cite-export-processors '((t rb)))

;;;###autoload
(defun rb-website-publish (&optional force)
  "Publish the site to `rb-website-root'/docs.
With FORCE (prefix argument), republish all files regardless of timestamps."
  (interactive "P")
  (let*
      ((blog (rb-website-blog "src-org/posts" "Writing"))
       (_ (rb-website-home "src-org/posts"))
       (org-publish-project-alist
        (rb-website--projects "rb" "docs" nil (and blog "/posts/")))
       ;; Plain code blocks: highlight.js colours them in the browser.
       (org-html-htmlize-output-type nil)
       (org-html-mathjax-options (rb-website--mathjax-options)))
    (rb-website-biblio)
    (org-publish-project "rb-all" force)
    (rb-website--write-feed "docs")))

;;;###autoload
(defun rb-website-preview (&optional force)
  "Publish the site and the drafts to `rb-website-root'/_preview.
Drafts land under /drafts/.  Nothing is written to docs/, so `make
publish' never picks them up.  The Writing entry of the menu leads to
the drafts' roll.  With FORCE, republish all files."
  (interactive "P")
  (let* ((posts (rb-website-blog "src-org/posts" "Writing"))
         (drafts (rb-website-blog "drafts" "Drafts" t))
         (_ (rb-website-home "src-org/posts"))
         (org-publish-project-alist
          (rb-website--projects
           "rb-preview" "_preview" t
           (cond
            (drafts
             "/drafts/")
            (posts
             "/posts/"))))
         (org-html-htmlize-output-type nil)
         (org-html-mathjax-options (rb-website--mathjax-options)))
    (rb-website-biblio)
    (org-publish-project "rb-preview-all" force)
    (rb-website--write-feed "_preview")))

(defun rb-website--projects (prefix pubdir drafts blog-url)
  "Return an `org-publish-project-alist' publishing into PUBDIR.
Project names start with PREFIX, so each output directory keeps its own
timestamp cache.  When DRAFTS is non-nil, also publish drafts/ to
PUBDIR/drafts.  The menu leads to the blog roll at BLOG-URL, if any."
  (let ((name (lambda (suffix) (concat prefix "-" suffix)))
        (out (rb-website--path pubdir))
        (pages
         `(:base-extension
           "org"
           :recursive t
           :publishing-function rb-website--publish-to-html
           :headline-levels 4
           :html-doctype "html5"
           :html-html5-fancy t
           :html-head-include-default-style nil
           :html-head-include-scripts nil
           :html-head ,(rb-website--html-head)
           :html-preamble ,(rb-website--header blog-url)
           :html-postamble
           ,(rb-website--read "templates/footer.html")
           :html-home/up-format ""
           :with-toc nil
           ;; snake_case words stay as written: only a_{b} is a subscript.
           :with-sub-superscript {}
           :section-numbers nil
           :auto-sitemap nil)))
    `((,(funcall name "pages")
       :base-directory ,(rb-website--path "src-org")
       :publishing-directory
       ,out
       ,@pages)
      ,@
      (when drafts
        `((,(funcall name "drafts")
           :base-directory ,(rb-website--path "drafts")
           :publishing-directory
           ,(expand-file-name "drafts" out)
           ,@pages)))
      (,(funcall name "css")
       :base-directory ,(rb-website--path "css")
       :base-extension "css\\|woff2?\\|ttf\\|otf\\|eot\\|svg"
       :publishing-directory ,(expand-file-name "css" out)
       :recursive t
       :publishing-function org-publish-attachment)
      (,(funcall name "static")
       :base-directory ,(rb-website--path "static")
       :base-extension "png\\|jpe?g\\|gif\\|svg\\|pdf\\|ico\\|webp\\|js"
       :publishing-directory ,out
       :recursive t
       :publishing-function org-publish-attachment)
      (,(funcall name "all")
       :components
       ,(mapcar
         name
         (if drafts
             '("pages" "drafts" "css" "static")
           '("pages" "css" "static")))))))

(provide 'rb-website)
;;; rb-website.el ends here
