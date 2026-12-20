;;; -*- lexical-binding: t; -*-
;; Added by Package.el.  This must come before configurations of
;; installed packages.  Don't delete this line.  If you don't want it,
;; just comment it out by adding a semicolon to the start of the line.
;; You may delete these explanatory comments.
;;(package-initialize)

;; Make startup faster by reducing the frequency of garbage
;; collection.  The default is 800 kilobytes.  Measured in bytes.
(setq gc-cons-threshold most-positive-fixnum)

(require 'use-package)

;; (load-file "~/.emacs.d/early-init.el")

(eval-after-load 'org
  (org-babel-load-file "~/.emacs.d/emacs.org"))

(eval-after-load 'org
  (org-babel-load-file "~/.emacs.d/orgmode.org"))

(eval-after-load 'org
  (org-babel-load-file "~/.emacs.d/misc.org"))


;; Loading my own libraries
;; (add-to-list 'load-path (expand-file-name "mylibs" "~/.emacs.d"))

;; (use-package coingecko)
(setq my-libraries
      '("coingecko"
        "cra"
        "rb-read"
        ;; "mina"
        "my_magit_forge"
        "mygithub"
        "invoice"
        "loopless"
        "org-rg"
        "just"
        "nixcfg"
        "garmin"
        "light"
        "autorandr"
        "vol"
        "ir"
        "prospect"
        "ox-whatsapp"
        "vacances-scolaires"
        "rb-gcal"
        "yt-elfeed"
        "pesees"
        "ox-tufte-fr"
        "mu4e-gmail-labels"
        "gmail-offload"
        "ai-agents"
        "config-reload"))

(cl-loop
 for lib in my-libraries
 do
 (let ((library (expand-file-name lib "~/.emacs.d/mylibs") ))
   (load-library library)
   (message "Loaded library %s" library)))

;; Features assembled by nix (~/nix-config/home/modules/emacs): compiled,
;; and loaded after the org files above, which still configure the
;; features they require. Absent until the first switch, hence noerror.
(load (expand-file-name "features/config" user-emacs-directory) t t)
       

;; Make gc pauses faster by decreasing the threshold.
(setq gc-cons-threshold (* 2 100 100))
(put 'downcase-region 'disabled nil)
(put 'upcase-region 'disabled nil)



(put 'list-timers 'disabled nil)
