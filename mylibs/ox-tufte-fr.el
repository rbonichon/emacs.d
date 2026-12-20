;;; ox-tufte-fr.el --- Export org en PDF Tufte (tufte-handout, français) -*- lexical-binding: t; -*-

;; Usage, dans un sous-arbre org :
;;   :EXPORT_LATEX_CLASS: tufte-handout-fr
;;   :EXPORT_LATEX_CLASS_OPTIONS: [a4paper,justified]
;;   :EXPORT_LATEX_COMPILER: lualatex
;; puis C-c C-e C-s l p (export du sous-arbre en PDF).
;;
;; - Les notes de bas de page org deviennent des notes en marge (sidenotes).
;; - Les nombres des cellules de tableau sont mis au format français
;;   (92738 -> 92 738, 2085.37 -> 2 085,37).
;; - Macros d'export pour citer une cellule d'un tableau nommé dans le texte :
;;   {{{cell(nom-tableau,@3$5)}}}            -> 2 085,37
;;   {{{pct(nom-tableau,@3$5,@14$5)}}}       -> 44 (part en %, arrondie)

(require 'ox-latex)
(require 'org-table)

(defconst rb/tufte-fr-class "tufte-handout-fr")

(add-to-list
 'org-latex-classes
 `(,rb/tufte-fr-class
   "\\documentclass{tufte-handout}
[NO-DEFAULT-PACKAGES]
[PACKAGES]
\\usepackage{fontspec}
\\usepackage[french]{babel}
\\usepackage{booktabs}
\\usepackage{xcolor}
\\usepackage{microtype}
\\usepackage{graphicx}
\\pagestyle{plain}
[EXTRA]"
   ("\\section{%s}" . "\\section*{%s}")
   ("\\subsection{%s}" . "\\subsection*{%s}")
   ("\\paragraph{%s}" . "\\paragraph*{%s}")))

(defun rb/tufte-fr-number (s &optional sep)
  "Mettre la chaîne numérique S au format français.
SEP sépare les milliers (par défaut une espace fine LaTeX). Une chaîne
qui n'est pas un nombre est rendue telle quelle."
  (let ((sep (or sep "\\,"))
        (s (string-trim (or s ""))))
    (if (not
         (string-match
          "\\`\\(-?\\)\\([0-9]+\\)\\(?:\\.\\([0-9]+\\)\\)?\\'" s))
        s
      (let* ((sign (match-string 1 s))
             (int (match-string 2 s))
             (dec (match-string 3 s))
             (groups '()))
        (while (> (length int) 3)
          (push (substring int -3) groups)
          (setq int (substring int 0 -3)))
        (push int groups)
        (concat
         sign (mapconcat #'identity groups sep)
         (when dec
           (concat "," dec)))))))

(defun rb/tufte-fr--table-cell-filter (cell backend info)
  "Mettre au format français le nombre en tête de CELL (export LaTeX)."
  (if (and (org-export-derived-backend-p backend 'latex)
           (equal (plist-get info :latex-class) rb/tufte-fr-class)
           (string-match
            "\\`\\([ \t]*\\)\\(-?[0-9]+\\(?:\\.[0-9]+\\)?\\)" cell))
      (concat
       (match-string 1 cell)
       (rb/tufte-fr-number (match-string 2 cell))
       (substring cell (match-end 0)))
    cell))

(add-to-list
 'org-export-filter-table-cell-functions
 #'rb/tufte-fr--table-cell-filter)

(defun rb/tufte-fr--remote (name ref)
  "Valeur brute de la cellule REF du tableau NAME."
  (let ((v (org-table-get-remote-range name ref)))
    (string-trim
     (if (listp v)
         (car v)
       v))))

(defun rb/tufte-fr-cell (name ref)
  "Cellule REF du tableau NAME, au format français, pour une macro d'export."
  (rb/tufte-fr-number (rb/tufte-fr--remote name ref) "@@latex:\\,@@"))

(defun rb/tufte-fr-pct (name ref total-ref)
  "Part, en % arrondi, de la cellule REF dans TOTAL-REF du tableau NAME."
  (number-to-string
   (round
    (* 100
       (/ (string-to-number
           (rb/tufte-fr--remote name ref))
          (float
           (string-to-number
            (rb/tufte-fr--remote name total-ref))))))))

(dolist (m
         '(("cell" . "(eval (rb/tufte-fr-cell $1 $2))")
           ("pct" . "(eval (rb/tufte-fr-pct $1 $2 $3))")))
  (setf (alist-get (car m) org-export-global-macros nil nil #'equal)
        (cdr m)))

(defun rb/tufte-fr--strip-id-links (backend)
  "Dans la copie d'export, remplacer les liens id: par leur description.
Sur papier, un lien vers une autre note org ne mène nulle part."
  (when (and (org-export-derived-backend-p backend 'latex)
             (or (org-find-property
                  "EXPORT_LATEX_CLASS" rb/tufte-fr-class)
                 (equal
                  (cadr
                   (assoc
                    "LATEX_CLASS"
                    (org-collect-keywords '("LATEX_CLASS"))))
                  rb/tufte-fr-class)))
    (goto-char (point-min))
    (while (re-search-forward
            "\\[\\[id:[^]]+\\]\\(?:\\[\\([^]]+\\)\\]\\)?\\]"
            nil t)
      (replace-match (or (match-string 1) "") t t))))

(add-hook
 'org-export-before-parsing-functions #'rb/tufte-fr--strip-id-links)

(defun rb/tufte-fr-export-pdf ()
  "Exporter le buffer en PDF Tufte, après recalcul des tableaux.
Si un titre porte la propriété EXPORT_LATEX_CLASS égale à
`rb/tufte-fr-class', seul ce sous-arbre est exporté ; sinon le fichier
entier, s'il déclare #+LATEX_CLASS: tufte-handout-fr (les sections
:noexport: sont alors exclues). Ouvre le PDF."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Pas un buffer org"))
  (let ((pos
         (org-find-property "EXPORT_LATEX_CLASS" rb/tufte-fr-class))
        (file-level
         (equal
          (cadr
           (assoc
            "LATEX_CLASS" (org-collect-keywords '("LATEX_CLASS"))))
          rb/tufte-fr-class)))
    (unless (or pos file-level)
      (user-error "Ni sous-arbre ni #+LATEX_CLASS: %s"
                  rb/tufte-fr-class))
    (org-table-recalculate-buffer-tables)
    (let ((pdf
           (save-excursion
             (when pos
               (goto-char pos))
             (org-latex-export-to-pdf nil (and pos t)))))
      (when (called-interactively-p 'any)
        (org-open-file pdf))
      pdf)))

(provide 'ox-tufte-fr)
;;; ox-tufte-fr.el ends here
