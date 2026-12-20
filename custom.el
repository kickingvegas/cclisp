;; -*- lexical-binding: t; -*-
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(Info-additional-directory-list '("/opt/local/share/info"))
 '(Info-hide-note-references 'hide)
 '(Info-refill-paragraphs t)
 '(Info-scroll-prefer-subnodes nil)
 '(Man-notify-method 'aggressive)
 '(Man-switches "-a")
 '(anju-help-menu-remove-emacs-tutorial t)
 '(anju-reconfigure-main-menu-hook
   '(anju-main-menu--reconfigure-file anju-main-menu--reconfigure-edit
                                      anju-main-menu--reconfigure-registers
                                      anju-main-menu--reconfigure-options
                                      anju-main-menu--reconfigure-bookmarks
                                      anju-main-menu--reconfigure-text-mode
                                      anju-main-menu--reconfigure-tools
                                      anju-main-menu--reconfigure-help
                                      anju-main-menu--reconfigure-imenu
                                      cc/reconfigure-tools-menu))
 '(apropos-do-all t)
 '(aqui-glyph "􀋒")
 '(aqui-inactive-glyph "􀋑")
 '(aqui-source :shortcuts)
 '(auto-insert-alist
   '((("\\.\\([Hh]\\|hh\\|hpp\\|hxx\\|h\\+\\+\\)\\'" . "C / C++ header")
      (replace-regexp-in-string "[^A-Z0-9]" "_"
                                (string-replace "+" "P"
                                                (upcase
                                                 (file-name-nondirectory
                                                  buffer-file-name))))
      "#ifndef " str n "#define " str "\12\12" _ "\12\12#endif")
     (("\\.\\([Cc]\\|cc\\|cpp\\|cxx\\|c\\+\\+\\)\\'" . "C / C++ program") nil
      "#include \""
      (let ((stem (file-name-sans-extension buffer-file-name)) ret)
        (dolist (ext '("H" "h" "hh" "hpp" "hxx" "h++") ret)
          (when (file-exists-p (concat stem "." ext))
            (setq ret (file-name-nondirectory (concat stem "." ext))))))
      & 34 | -10)
     (("[Mm]akefile\\'" . "Makefile") . "makefile.inc")
     (html-mode lambda nil (sgml-tag "html"))
     (plain-tex-mode . "tex-insert.tex") (bibtex-mode . "tex-insert.tex")
     (latex-mode "options, RET: " "\\documentclass[" str & 93 | -1 123
                 (read-string "class: ") "}\12"
                 ("package, %s: " "\\usepackage[" (read-string "options, RET: ")
                  & 93 | -1 123 str "}\12")
                 _ "\12\\begin{document}\12" _ "\12\\end{document}")
     (("/bin/.*[^/]\\'" . "Shell-Script mode magic number") lambda nil
      (if (eq major-mode (default-value 'major-mode)) (sh-mode)))
     (ada-mode . ada-header)
     (("\\.[1-9]\\'" . "Man page skeleton") "Short description: "
      ".\\\" Copyright (C), " (format-time-string "%Y") "  "
      (getenv "ORGANIZATION") | (progn user-full-name)
      "\12.\\\" You may distribute this file under the terms of the GNU Free\12.\\\" Documentation License.\12.TH "
      (file-name-base (buffer-file-name)) " "
      (file-name-extension (buffer-file-name)) " "
      (format-time-string "%Y-%m-%d ") "\12.SH NAME\12"
      (file-name-base (buffer-file-name)) " \\- " str "\12.SH SYNOPSIS\12.B "
      (file-name-base (buffer-file-name)) "\12" _
      "\12.SH DESCRIPTION\12.SH OPTIONS\12.SH FILES\12.SH \"SEE ALSO\"\12.SH BUGS\12.SH AUTHOR\12"
      (user-full-name)
      '(if (search-backward "&" (line-beginning-position) t)
           (replace-match (capitalize (user-login-name)) t t))
      '(end-of-line 1) " <" (progn user-mail-address) ">\12")
     (".dir-locals.el" nil ";;; Directory Local Variables\12"
      ";;; For more information see (info \"(emacs) Directory Variables\")\12\12"
      "(("
      '(setq v1
             (let (modes)
               (mapatoms
                (lambda (mode)
                  (let ((name (symbol-name mode)))
                    (when (string-match "-mode$" name) (push name modes)))))
               (sort modes 'string<)))
      (completing-read "Local variables for mode: " v1 nil t) " . (("
      (let
          ((all-variables
            (apropos-internal ".*"
                              (lambda (symbol)
                                (and (boundp symbol)
                                     (get symbol 'variable-documentation))))))
        (completing-read "Variable to set: " all-variables))
      " . " (completing-read "Value to set it to: " nil) "))))\12")
     (("\\.el\\'" . "Emacs Lisp header") "Short description: " ";;; "
      (file-name-nondirectory (buffer-file-name)) " --- " str
      (make-string (max 2 (- 80 (current-column) 27)) 32)
      "-*- lexical-binding: t; -*-" '(setq lexical-binding t)
      "\12\12;; Copyright (C) " (format-time-string "%Y") "  "
      (getenv "ORGANIZATION") | (progn user-full-name) "\12\12;; Author: "
      (user-full-name)
      '(if (search-backward "&" (line-beginning-position) t)
           (replace-match (capitalize (user-login-name)) t t))
      '(end-of-line 1) " <" (progn user-mail-address) ">\12;; Keywords: "
      '(require 'finder)
      '(setq v1
             (mapcar (lambda (x) (list (symbol-name (car x))))
                     finder-known-keywords)
             v2
             (mapconcat (lambda (x) (format "%12s:  %s" (car x) (cdr x)))
                        finder-known-keywords "\12"))
      ((let ((minibuffer-help-form v2))
         (completing-read "Keyword, C-h: " v1 nil t))
       str ", ")
      & -2
      "\12\12;; This program is free software; you can redistribute it and/or modify\12;; it under the terms of the GNU General Public License as published by\12;; the Free Software Foundation, either version 3 of the License, or\12;; (at your option) any later version.\12\12;; This program is distributed in the hope that it will be useful,\12;; but WITHOUT ANY WARRANTY; without even the implied warranty of\12;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the\12;; GNU General Public License for more details.\12\12;; You should have received a copy of the GNU General Public License\12;; along with this program.  If not, see <https://www.gnu.org/licenses/>.\12\12;;; Commentary:\12\12;; "
      _ "\12\12;;; Code:\12\12\12\12(provide '"
      (file-name-base (buffer-file-name)) ")\12;;; "
      (file-name-nondirectory (buffer-file-name)) " ends here\12")
     (("\\.texi\\(nfo\\)?\\'" . "Texinfo file skeleton") "Title: "
      "\\input texinfo   @c -*-texinfo-*-\12@c %**start of header\12@setfilename "
      (file-name-base (buffer-file-name)) ".info\12" "@settitle " str
      "\12@c %**end of header\12@copying\12"
      (setq short-description (read-string "Short description: ")) ".\12\12"
      "Copyright @copyright{} " (format-time-string "%Y") "  "
      (getenv "ORGANIZATION") | (progn user-full-name)
      "\12\12@quotation\12Permission is granted to copy, distribute and/or modify this document\12under the terms of the GNU Free Documentation License, Version 1.3\12or any later version published by the Free Software Foundation;\12with no Invariant Sections, no Front-Cover Texts, and no Back-Cover Texts.\12A copy of the license is included in the section entitled ``GNU\12Free Documentation License''.\12\12A copy of the license is also available from the Free Software\12Foundation Web site at @url{https://www.gnu.org/licenses/fdl.html}.\12\12@end quotation\12\12The document was typeset with\12@uref{https://www.gnu.org/software/texinfo/, GNU Texinfo}.\12\12@end copying\12\12@titlepage\12@title "
      str "\12@subtitle " short-description "\12@author "
      (getenv "ORGANIZATION") | (progn user-full-name) " <"
      (progn user-mail-address)
      ">\12@page\12@vskip 0pt plus 1filll\12@insertcopying\12@end titlepage\12\12@c Output the table of the contents at the beginning.\12@contents\12\12@ifnottex\12@node Top\12@top "
      str
      "\12\12@insertcopying\12@end ifnottex\12\12@c Generate the nodes for this menu with `C-c C-u C-m'.\12@menu\12@end menu\12\12@c Update all node entries with `C-c C-u C-n'.\12@c Insert new nodes with `C-c C-c n'.\12@node Chapter One\12@chapter Chapter One\12\12"
      _
      "\12\12@node Copying This Manual\12@appendix Copying This Manual\12\12@menu\12* GNU Free Documentation License::  License for copying this manual.\12@end menu\12\12@c Get fdl.texi from https://www.gnu.org/licenses/fdl.html\12@include fdl.texi\12\12@node Index\12@unnumbered Index\12\12@printindex cp\12\12@bye\12")
     (("\\.py\\'" . "Python") . "python3_script_skeleton_2024.py")
     (("\\.sh\\'" . "Shell Script") . "bash-template.sh")))
 '(auto-insert-directory "~/Templates")
 '(auto-insert-mode t)
 '(bibtex-clean-entry-hook '(bibtex-fill-entry))
 '(bibtex-completion-bibliography '("~/org/bib/references.bib"))
 '(bibtex-dialect 'biblatex)
 '(bookmark-automatically-show-annotations nil)
 '(bookmark-save-flag 1)
 '(browse-url-handlers
   '(("^https?://github\\.com" lambda (url &rest args) (pwa "github" url))
     ("^https?://\\(youtube\\.com\\|youtu\\.be\\|www\\.youtube\\.com\\)" lambda
      (url &rest args) (pwa "youtube" url))
     ("^https?://\\(twitch\\.tv\\|www\\.twitch\\.tv\\)" lambda (url &rest args)
      (pwa "twitch" url))
     ("^https?://www\\.kanopy\\.com" lambda (url &rest args) (pwa "kanopy" url))
     ("^https?://www\\.peacocktv\\.com" lambda (url &rest args)
      (pwa "peacock" url))
     ("^https?://www\\.reddit\\.com" lambda (url &rest args) (pwa "reddit" url))
     ("^https?://www\\.netflix\\.com" lambda (url &rest args)
      (pwa "netflix" url))
     ("^https?://sfba\\.social" lambda (url &rest args) (pwa "sfba" url))
     ("^https?://\\(instagram\\.com\\|www\\.instagram\\.com\\)" lambda
      (url &rest args) (pwa "instagram" url))
     ("^https?://\\(peacocktv\\.com\\|www\\.peacocktv\\.com\\)" lambda
      (url &rest args) (pwa "peacock" url))
     ("^https?://\\(netflix\\.com\\|www\\.netflix\\.com\\)" lambda
      (url &rest args) (pwa "netflix" url))
     ("^https?://appstoreconnect\\.apple\\.com" lambda (url &rest args)
      (pwa "connect" url))
     ("^https?://\\(reddit\\.com\\|www\\.reddit\\.com\\)" lambda
      (url &rest args) (pwa "reddit" url))))
 '(burnish-browse-url-function 'burnish-browse-url-macos-background)
 '(burnish-export-functions
   '((latex-pdf-async . burnish-export-latex-pdf-async)
     (info-async . burnish-export-info-async)
     (odt-async . burnish-export-odt-async) (md-async . burnish-export-md-async)
     (html-async . burnish-export-html-async) (html . burnish-export-html)
     (md . burnish-export-md) (odt . burnish-export-odt)
     (gfm . cc/burnish-export-gfm) (info . burnish-export-info)
     (latex-pdf . burnish-export-latex-pdf)
     (re-reveal . cc/burnish-export-re-reveal)
     (kvtexinfo . cc/burnish-export-kvtexinfo)
     (yms-dashboard . cc/yms-dashboard-publish)))
 '(calc-kill-line-numbering nil)
 '(calendar-latitude 37.7641666667)
 '(calendar-location-name '(format "%s, San Francisco" "Inner Sunset"))
 '(calendar-longitude -122.475277778)
 '(calendar-mark-diary-entries-flag t)
 '(calendar-mark-holidays-flag t)
 '(calendar-move-hook
   '(calendar-update-mode-line (lambda nil (diary-view-entries 1))))
 '(case-fold-search t)
 '(casual-lib-use-unicode t)
 '(casual-timezone-datestamp-format "%a %b %-e %Y, %k:%M")
 '(cc/days-until-db
   '((nye "2026-12-31" "%d days until New Year’s Eve")
     (voting "2028-11-07" "%d days until U.S. 2028 Presidential Election")
     (mothers-day "2027-05-09" "%d days until Mother's Day")
     (bday "2026-12-06" "%d days until your birthday")
     (thanksgiving "2026-11-26" "%d days until Thanksgiving")
     (xmas "2026-12-25" "%d days until Christmas")
     (lunar-new-year "2027-02-06" "%d days until Lunar New Year")))
 '(column-number-mode t)
 '(company-dabbrev-downcase nil)
 '(compilation-auto-jump-to-first-error 'first-known)
 '(compilation-scroll-output t)
 '(compile-command "make -k ")
 '(confirm-kill-emacs 'y-or-n-p)
 '(context-menu-functions
   '(anju-context-menu-elisp anju-context-menu-edebug-eval anju-context-menu-xref
                             anju-context-menu-compile anju-context-menu-dired
                             cc/context-menu-dired anju-context-menu-org-mode
                             anju-context-menu-org-agenda
                             anju-context-menu-info-mode
                             anju-context-menu-make-mode cc/context-menu-journal
                             anju-context-menu-buffers anju-context-menu-region
                             cc/context-menu-dictionary cc/context-menu-region
                             anju-context-menu-narrow anju-context-menu-open-in
                             cc/context-menu-open-in anju-context-menu-vc
                             anju-context-menu-markup
                             anju-context-menu-wordcount
                             anju-context-menu-rectangle context-menu-undo
                             context-menu-region
                             anju-context-menu-region-extension
                             anju-context-menu-window context-menu-send-to))
 '(current-language-environment "English")
 '(cursor-type 'bar)
 '(custom-safe-themes
   '("fee7287586b17efbfda432f05539b58e86e059e78006ce9237b8732fde991b4c"
     "d677ef584c6dfc0697901a44b885cc18e206f05114c8a3b7fde674fce6180879"
     "8aebf25556399b58091e533e455dd50a6a9cba958cc4ebb0aab175863c25b9a4" default))
 '(dabbrev-case-fold-search 'case-fold-search)
 '(dabbrev-upcase-means-case-search t)
 '(delete-by-moving-to-trash t)
 '(delete-selection-mode t)
 '(diary-list-entries-hook '(diary-sort-entries))
 '(diary-mark-entries-hook nil)
 '(diary-nongregorian-listing-hook '(diary-chinese-list-entries))
 '(diary-nongregorian-marking-hook '(diary-chinese-mark-entries))
 '(dictionary-server "dict.org")
 '(dired-auto-revert-buffer t)
 '(dired-dwim-target 'dired-dwim-target-next)
 '(dired-guess-shell-alist-user '(("" "open")))
 '(dired-listing-switches
   "-lh --group-directories-first --time-style=long-iso -g --no-group")
 '(dired-mouse-drag-files 'move)
 '(dired-movement-style 'cycle)
 '(dired-use-ls-dired t)
 '(dired-vc-rename-file t)
 '(display-buffer-alist
   '(("\\*eshell\\*" (display-buffer-at-bottom) (window-height . 0.23)
      (dedicated . t))
     ("\\*Occur\\*" (display-buffer-reuse-window display-buffer-below-selected)
      (dedicated . t) (body-function . select-window))
     ("\\*grep\\*" nil (body-function . select-window))
     ("\\*shell\\*" (display-buffer-reuse-window display-buffer-below-selected))
     ("\\*Async Shell Command\\*"
      (display-buffer-reuse-window display-buffer-below-selected)
      (window-height . 0.1))))
 '(display-time-day-and-date t)
 '(display-time-mode t)
 '(ebib-bibtex-dialect 'biblatex)
 '(ebib-default-directory "~/org/bib")
 '(ebib-preload-bib-files '("~/org/bib/references.bib"))
 '(ediff-keep-variants nil)
 '(ediff-split-window-function 'split-window-horizontally)
 '(ediff-window-setup-function 'ediff-setup-windows-plain)
 '(elfeed-feeds
   '(("https://developer.apple.com/news/site-updates/rss/site-updates.rss" apple)
     ("https://developer.apple.com/news/rss/news.rss" apple)
     ("https://developer.apple.com/news/releases/rss/releases.rss" apple)
     ("https://news.ycombinator.com/rss" tech hn)
     ("http://yummymelon.com/devnull/feeds/all.atom.xml" devnull)
     ("https://daringfireball.net/feeds/main" tech df)
     ("https://www.theverge.com/rss/index.xml" tech verge)
     ("https://rss.nytimes.com/services/xml/rss/nyt/HomePage.xml" nyt)
     ("https://feeds.arstechnica.com/arstechnica/index" tech ars)
     ("http://feeds.washingtonpost.com/rss/national?itid=lk_inline_manual_32"
      wapo national)
     ("http://feeds.washingtonpost.com/rss/world?itid=lk_inline_manual_36" wapo
      world)
     ("http://feeds.washingtonpost.com/rss/business?itid=lk_inline_manual_37"
      wapo business)
     ("https://rss.nytimes.com/services/xml/rss/nyt/World.xml" world nyt)
     ("https://rss.nytimes.com/services/xml/rss/nyt/Arts.xml" arts nyt)
     ("https://rss.nytimes.com/services/xml/rss/nyt/FashionandStyle.xml" style
      nyt)
     ("https://rss.nytimes.com/services/xml/rss/nyt/Health.xml" health nyt)
     ("https://rss.nytimes.com/services/xml/rss/nyt/Sports.xml" nyt sports)
     ("https://rss.nytimes.com/services/xml/rss/nyt/Technology.xml" tech nyt)
     ("https://rss.nytimes.com/services/xml/rss/nyt/Business.xml" business nyt)
     ("https://irreal.org/blog/?feed=rss2" tech emacs)
     ("https://9to5mac.com/rss" apple tech)
     ("https://spectrum.ieee.org/rss" spectrum tech)
     ("https://feeds.macrumors.com/MacRumors-All" apple tech)
     ("https://sachachua.com/blog/feed" tech emacs)
     ("https://erinkissane.com/feed.rss" opinion tech)
     ("https://www.avclub.com/rss" media)
     ("https://sf.eater.com/rss/index.xml" sf food)
     ("https://missionlocal.org/feed" sf) ("https://sfstandard.com/feed/" sf)))
 '(enable-recursive-minibuffers t)
 '(erc-autojoin-channels-alist
   '((Libera.Chat "#iphonedev" "#macports" "#emacs-til" "#org-mode" "#emacs"
                  "#python")))
 '(erc-autojoin-timing 'ident)
 '(erc-fill-function 'erc-fill-static)
 '(erc-fill-static-center 22)
 '(erc-header-line-face-method t)
 '(erc-hide-list '("JOIN" "PART" "QUIT"))
 '(erc-lurker-hide-list '("JOIN" "PART" "QUIT"))
 '(erc-modules
   '(autojoin button completion fill imenu irccontrols keep-place list match menu
              move-to-prompt netsplit networks nicks readonly ring
              scrolltobottom spelling stamp track))
 '(erc-nick "kickingvegas")
 '(erc-prompt "💬›")
 '(erc-prompt-for-nickserv-password nil)
 '(erc-server "irc.libera.chat")
 '(erc-try-new-nick-p nil)
 '(eshell-expand-input-functions '(eshell-expand-history-references))
 '(eshell-modules-list
   '(eshell-alias eshell-banner eshell-basic eshell-cmpl eshell-dirs eshell-glob
                  eshell-hist eshell-ls eshell-pred eshell-prompt eshell-script
                  eshell-term eshell-unix))
 '(eshell-scroll-to-bottom-on-input 'this)
 '(eshell-scroll-to-bottom-on-output 'this)
 '(eshell-visual-commands
   '("vi" "vim" "screen" "tmux" "top" "htop" "less" "more" "lynx" "links" "ncftp"
     "mutt" "pine" "tin" "trn" "elm" "gdu-go"))
 '(eshell-visual-options '(("git" "--help" "--paginate") ("ps" "-ef")))
 '(eshell-visual-subcommands '(("git" "log" "diff" "show") ("swift" "repl")))
 '(fill-column 80)
 '(gah-username "kickingvegas")
 '(git-link-open-in-browser t)
 '(global-auto-revert-mode t)
 '(global-auto-revert-non-file-buffers t)
 '(global-mark-ring-max 8)
 '(gnuplot-echo-command-line-flag nil)
 '(gnuplot-image-format "svg")
 '(gnuplot-info-display 'frame)
 '(graphviz-dot-indent-width 4)
 '(graphviz-dot-preview-extension "svg")
 '(help-window-select t)
 '(hi-lock-auto-select-face t)
 '(highlight-nonselected-windows nil)
 '(hippie-expand-try-functions-list
   '(try-expand-dabbrev try-expand-line try-expand-list
                        try-expand-dabbrev-all-buffers
                        try-complete-file-name-partially try-complete-file-name
                        try-expand-all-abbrevs try-expand-dabbrev-from-kill
                        try-complete-lisp-symbol-partially
                        try-complete-lisp-symbol))
 '(holiday-other-holidays '((holiday-fixed 6 19 "Juneteenth")))
 '(ibuffer-deletion-char 10005)
 '(ibuffer-formats
   '((mark modified read-only locked " " (name 25 25 :left :elide) " "
           (size 9 -1 :right) " " (mode 16 16 :left :elide) " "
           filename-and-process)
     (mark " " (name 16 -1) " " filename)))
 '(ibuffer-locked-char 119923)
 '(ibuffer-marked-char 10095)
 '(ibuffer-modified-char 9998)
 '(ibuffer-read-only-char 8856)
 '(ibuffer-saved-filter-groups
   '(("main" ("org-agenda" (name . "Org Agenda")) ("erc" (mode . erc-mode))
      ("documentation"
       (or (mode . makefile-mode) (mode . Info-mode) (mode . help-mode)))
      ("posts" (directory . "org/posts/"))
      ("presentations" (directory . "org/presentations/"))
      ("anju" (directory . "Projects/elisp/anju/"))
      ("casual" (directory . "Projects/elisp/casual/"))
      ("burnish" (directory . "Projects/elisp/burnish/"))
      ("bpo" (directory . "Projects/bpo/"))
      ("counterpart" (directory . "Projects/counterpart/"))
      ("devnull"
       (or (name . "*pelican-devnull*")
           (directory . "Projects/pelican/devnull/")
           (directory . "Projects/devnull/")))
      ("now-playing" (directory . "Projects/elisp/now-playing/"))
      ("cclisp" (directory . "emacs/cclisp/"))
      ("casual-gnuplot project" (directory . "Projects/casual-gnuplot/"))
      ("numeri" (directory . "Projects/elisp/numeri/"))
      ("scrim" (directory . "Projects/scrim/Development/scrim/"))
      ("restlib" (directory . "Projects/elisp/restlib/"))
      ("aqui" (directory . "Projects/elisp/aqui/"))
      ("triode" (directory . "Projects/elisp/triode/"))
      ("mdired" (directory . "Projects/elisp/mdired/"))
      ("shazam" (directory . "Projects/elisp/shazam/"))
      ("casual-gnuplot" (directory . "Projects/elisp/casual-gnuplot/"))
      ("casual-suite" (directory . "Projects/elisp/casual-suite/"))
      ("casual-avy" (directory . "Projects/elisp/casual-avy/"))
      ("casual-symbol-overlay"
       (directory . "Projects/elisp/casual-symbol-overlay/"))
      ("calle24" (directory . "Projects/elisp/calle24/"))
      ("yms-dashboard" (directory . "Projects/yms-dashboard/"))
      ("desktop" (directory . "Desktop/"))
      ("downloads" (directory . "Downloads/"))
      ("worg" (directory . "Projects/vendor/worg/"))
      ("elisp"
       (or (directory . ".config/emacs/elpa/")
           (directory . "Emacs.app/Contents/Resources/lisp/")))
      ("org" (and (directory . "org/") (mode . org-mode))))))
 '(ibuffer-saved-filters
   '(("numeri" (directory . "Projects/elisp/numeri"))
     ("Org Agenda" (name . "Org Agenda"))
     ("Casual" (directory . "Projects/elisp/casual"))
     ("Documentation"
      (or (mode . Man-mode) (mode . Info-mode) (mode . help-mode)))
     ("Casual Symbol Overlay"
      (directory . "Projects/elisp/casual-symbol-overlay"))
     ("Casual Suite" (directory . "Projects/elisp/casual-suite"))
     ("Casual Avy" (directory . "Projects/elisp/casual-avy"))
     ("cclisp" (directory . "cclisp")) ("Desktop" (directory . "Desktop"))
     ("Org Files" (and (directory . "org") (mode . org-mode)))
     ("Elisp Packages"
      (or (directory . ".config/emacs/elpa")
          (directory . "Emacs.app/Contents/Resources/lisp")))
     ("programming"
      (or (derived-mode . prog-mode) (mode . ess-mode) (mode . compilation-mode)))
     ("text document" (and (derived-mode . text-mode) (not (starred-name))))
     ("TeX"
      (or (derived-mode . tex-mode) (mode . latex-mode) (mode . context-mode)
          (mode . ams-tex-mode) (mode . bibtex-mode)))
     ("web"
      (or (derived-mode . sgml-mode) (derived-mode . css-mode)
          (mode . javascript-mode) (mode . js2-mode) (mode . scss-mode)
          (derived-mode . haml-mode) (mode . sass-mode)))
     ("gnus"
      (or (mode . message-mode) (mode . mail-mode) (mode . gnus-group-mode)
          (mode . gnus-summary-mode) (mode . gnus-article-mode)))))
 '(ibuffer-show-empty-filter-groups nil)
 '(ibuffer-use-header-line t)
 '(ignored-local-variable-values
   '((vc-prepare-patches-separately) (diff-add-log-use-relative-names . t)
     (vc-git-annotate-switches . "-w")))
 '(image-load-path
   '("~/.config/emacs/calle24/images"
     "/Applications/MacPorts/Emacs.app/Contents/Resources/etc/images/"
     "/snap/emacs/current/usr/share/emacs/30.1/etc/images/" data-directory
     load-path))
 '(imenu-flatten 'annotation)
 '(indent-tabs-mode nil)
 '(indicate-empty-lines t)
 '(inhibit-startup-screen t)
 '(isearch-allow-scroll 'unlimited)
 '(isearch-lazy-count t)
 '(kill-do-not-save-duplicates t)
 '(kill-whole-line t)
 '(lazy-count-prefix-format nil)
 '(lazy-count-suffix-format " [%s of %s]")
 '(locate-command "mdfind")
 '(lunar-phase-names '("🌑 New" "🌓 First Quarter" "🌕 Full" "🌗 Last Quarter"))
 '(magit-copy-revision-abbreviated t)
 '(magit-save-repository-buffers 'dontask)
 '(mark-ring-max 6)
 '(markdown-command "multimarkdown")
 '(markdown-header-scaling nil)
 '(minibuffer-depth-indicate-mode t)
 '(mouse-autoselect-window nil)
 '(mouse-wheel-flip-direction t)
 '(mouse-wheel-progressive-speed t)
 '(mouse-wheel-tilt-scroll t)
 '(mouse-yank-at-point t)
 '(now-playing-dismiss-menu-for-playpause nil)
 '(ns-alternate-modifier 'super)
 '(ns-right-alternate-modifier 'hyper)
 '(org-agenda-files '("~/org/"))
 '(org-agenda-include-diary t)
 '(org-agenda-sorting-strategy
   '((agenda habit-down time-up priority-down category-up)
     (todo priority-down scheduled-down todo-state-down timestamp-down)
     (tags todo-state-down priority-down timestamp-down category-up)
     (search todo-state-down priority-down timestamp-down time-up category-up)))
 '(org-agenda-start-with-log-mode '(closed clock))
 '(org-agenda-sticky t)
 '(org-agenda-window-setup 'other-window)
 '(org-babel-python-command "python3")
 '(org-blank-before-new-entry '((heading . t) (plain-list-item . auto)))
 '(org-clock-in-resume t)
 '(org-clock-in-switch-to-state "IN_PROGRESS")
 '(org-clock-out-switch-to-state "WAITING")
 '(org-clock-persist t)
 '(org-clock-sound "/System/Library/Sounds/Glass.aiff")
 '(org-confirm-babel-evaluate nil)
 '(org-default-notes-file "~/org/notes.org")
 '(org-display-remote-inline-images 'cache)
 '(org-export-allow-bind-keywords t)
 '(org-export-backends '(ascii html icalendar latex md odt texinfo))
 '(org-export-with-smart-quotes t)
 '(org-export-with-sub-superscripts '{})
 '(org-export-with-toc nil)
 '(org-goto-interface 'outline-path-completion)
 '(org-hide-emphasis-markers t)
 '(org-hide-leading-stars t)
 '(org-html-postamble nil)
 '(org-icalendar-include-todo t)
 '(org-icalendar-use-scheduled '(event-if-todo event-if-todo-not-done todo-start))
 '(org-imenu-depth 7)
 '(org-insert-heading-respect-content t)
 '(org-latex-classes
   '(("article" "\\documentclass[11pt]{article}"
      ("\\section{%s}" . "\\section*{%s}")
      ("\\subsection{%s}" . "\\subsection*{%s}")
      ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
      ("\\paragraph{%s}" . "\\paragraph*{%s}")
      ("\\subparagraph{%s}" . "\\subparagraph*{%s}"))
     ("report" "\\documentclass[11pt]{report}" ("\\part{%s}" . "\\part*{%s}")
      ("\\chapter{%s}" . "\\chapter*{%s}") ("\\section{%s}" . "\\section*{%s}")
      ("\\subsection{%s}" . "\\subsection*{%s}")
      ("\\subsubsection{%s}" . "\\subsubsection*{%s}"))
     ("book" "\\documentclass[11pt]{book}" ("\\part{%s}" . "\\part*{%s}")
      ("\\chapter{%s}" . "\\chapter*{%s}") ("\\section{%s}" . "\\section*{%s}")
      ("\\subsection{%s}" . "\\subsection*{%s}")
      ("\\subsubsection{%s}" . "\\subsubsection*{%s}"))
     ("simpleresumecv" "\\documentclass[11pt]{simpleresumecv}"
      ("\\section{%s}" . "\\section*{%s}")
      ("\\subsection{%s}" . "\\subsection*{%s}")
      ("\\subsubsection{%s}" . "\\subsubsection*{%s}"))
     ("letter" "\\documentclass[11pt]{letter}"
      ("\\section{%s}" . "\\section*{%s}")
      ("\\\\subsection{%s}" . "\\\\subsection*{%s}")
      ("\\\\subsubsection{%s}" . "\\\\subsubsection{*%s}"))))
 '(org-latex-compiler "xelatex")
 '(org-latex-pdf-process
   '("%latex -interaction nonstopmode --shell-escape -output-directory %o %f"
     "%latex -interaction nonstopmode --shell-escape -output-directory %o %f"
     "%latex -interaction nonstopmode --shell-escape -output-directory %o %f"))
 '(org-latex-prefer-user-labels t)
 '(org-log-done 'time)
 '(org-log-state-notes-insert-after-drawers t)
 '(org-outline-path-complete-in-steps nil)
 '(org-plantuml-jar-path "/opt/local/share/java/plantuml/plantuml.jar")
 '(org-re-reveal-theme "moon")
 '(org-refile-targets '((nil :maxlevel . 3) (org-agenda-files :maxlevel . 3)))
 '(org-show-notification-handler 'cc/display-notification)
 '(org-src-lang-modes
   '(("ocaml" . tuareg) ("elisp" . emacs-lisp) ("ditaa" . artist)
     ("asymptote" . asy) ("dot" . graphviz-dot) ("sqlite" . sql)
     ("calc" . fundamental) ("C" . c) ("cpp" . c++) ("C++" . c++)
     ("screen" . shell-script) ("shell" . sh) ("bash" . sh)
     ("plantuml" . plantuml) ("swift" . swift) ("swiftui" . swift)
     ("graphviz" . graphviz) ("mscgen" . mscgen)))
 '(org-startup-folded 'nofold)
 '(org-startup-with-link-previews t)
 '(org-superstar-headline-bullets-list '(10687 10070 10040 10047))
 '(org-superstar-leading-bullet 32)
 '(org-support-shift-select t)
 '(org-texinfo-classes
   '(("info" "@documentencoding AUTO\12@documentlanguage AUTO"
      ("@chapter %s" "@unnumbered %s" "@chapheading %s" "@appendix %s")
      ("@section %s" "@unnumberedsec %s" "@heading %s" "@appendixsec %s")
      ("@subsection %s" "@unnumberedsubsec %s" "@subheading %s"
       "@appendixsubsec %s")
      ("@subsubsection %s" "@unnumberedsubsubsec %s" "@subsubheading %s"
       "@appendixsubsubsec %s"))
     ("casual" "@documentencoding AUTO\12@documentlanguage AUTO"
      ("@chapter %s" "@unnumbered %s" "@chapheading %s" "@appendix %s")
      ("@section %s" "@unnumberedsec %s" "@subheading %s" "@appendixsec %s")
      ("@subsection %s" "@unnumberedsubsec %s" "@subheading %s"
       "@appendixsubsec %s")
      ("@subsubsection %s" "@unnumberedsubsubsec %s" "@subsubheading %s"
       "@appendixsubsubsec %s"))))
 '(org-todo-keyword-faces
   '(("TODO" :background "pale green" :foreground "dark green" :box
      (:line-width (1 . 1) :color "grey" :style "flat-button") :inverse-video t
      :height 0.8)
     ("IN_PROGRESS" :background "black" :foreground "light green" :box
      (:line-width (1 . 1) :color "grey" :style "flat-button") :inverse-video t
      :height 0.8)
     ("WAITING" :background "navajo white" :foreground "dark goldenrod" :box
      (:line-width (1 . 1) :color "grey" :style "flat-button") :inverse-video t
      :height 0.8)
     ("VERIFY" :background "navajo white" :foreground "medium slate blue" :box
      (:line-width (1 . 1) :color "grey" :style "flat-button") :inverse-video t
      :height 0.8)
     ("DONE" :background "gray52" :foreground "gray15" :box
      (:line-width (1 . 1) :color "grey" :style "flat-button") :inverse-video t
      :height 0.8)
     ("CANCELED" :background "DeepPink1" :foreground "gray15" :box
      (:line-width (1 . 1) :color "grey" :style "flat-button") :inverse-video t
      :height 0.8)))
 '(org-todo-keywords
   '((sequence "TODO(t)" "IN_PROGRESS(i)" "WAITING(w)" "VERIFY(v)" "|" "DONE(d)")
     (sequence "|" "CANCELED(c)")))
 '(org-use-speed-commands t)
 '(org-yank-image-save-method "~/org/images/clipped")
 '(package-archives
   '(("gnu" . "http://elpa.gnu.org/packages/")
     ("melpa" . "https://melpa.org/packages/")))
 '(package-install-upgrade-built-in t)
 '(package-selected-packages
   '(aqui async auto-complete bind-key calfw calle24 citeproc company
          company-org-block countdown csv-mode debbugs diff-hl
          dired-rsync-transient disk-usage ebib edit-indirect editorconfig eglot
          eldoc elfeed erc eshell-git-prompt expand-region faceup fireplace
          flycheck-package git-link gnuplot go-mode good-scroll google-this
          google-translate graphviz-dot-mode helm-bibtex helm-pass helm-swoop
          htmlize idlwave iedit js2-mode json-mode jsonian jsonrpc kanban
          ledger-mode lorem-ipsum magit markdown-mode math-symbol-lists neotree
          numeri ob-swift ob-swiftui org-outline-numbering org-ql org-re-reveal
          org-superstar osx-dictionary ox-gfm ox-gist ox-jira ox-slack ox-trac
          package-lint paredit password-store pbcopy pkg-info plantuml-mode
          project python pyvenv rainbow-mode restlib reveal-in-folder rfc-mode
          scpaste shazam show-font smart-mode-line-powerline-theme soap-client
          solarized-theme sqlite-mode-extras sr-speedbar svg-clock swift-mode
          swift-ts-mode symbol-overlay tj3-mode toc-org track-changes tramp
          transmission transpose-frame treemacs triode use-package verilog-mode
          visual-regexp visual-regexp-steroids vtable webpaste wgrep which-key
          window-tool-bar xref yaml-mode yasnippet yasnippet-snippets ztree))
 '(pages-directory-for-adding-new-page-before-current-page-p nil)
 '(plantuml-default-exec-mode 'executable)
 '(plantuml-executable-path "/opt/local/bin/plantuml")
 '(plantuml-indent-level 4)
 '(prettify-symbols-unprettify-at-point 'right-edge)
 '(py-shell-name "python3" t)
 '(python-shell-interpreter "python3")
 '(reb-re-syntax 'string)
 '(remote-file-name-inhibit-delete-by-moving-to-trash t)
 '(require-final-newline t)
 '(safe-local-variable-directories '("/Users/cchoi/Projects/vendor/worg/"))
 '(safe-local-variable-values
   '((burnish-backend . md-async) (burnish-backend . html-async)
     (burnish-backend . odt-async) (burnish-backend . info-async)
     (burnish-backend . latex-pdf-async) (burnish-backend . yms-dashboard)
     (burnish-backend . kvtexinfo) (burnish-backend . md)
     (burnish-backend . gfm) (burnish-backend . re-reveal)
     (burnish-backend . html) (burnish-backend . odt) (burnish-backend . info)
     (burnish-backend . latex-pdf)
     (eval and buffer-file-name (not (eq major-mode 'package-recipe-mode))
           (or (require 'package-recipe-mode nil t)
               (let ((load-path (cons "../package-build" load-path)))
                 (require 'package-recipe-mode nil t)))
           (package-recipe-mode))
     (vc-git-annotate-switches . "-w")))
 '(save-interprogram-paste-before-kill t)
 '(save-place-mode t)
 '(savehist-mode t)
 '(scroll-bar-mode t)
 '(scroll-conservatively 0)
 '(scroll-error-top-bottom t)
 '(scroll-margin 0)
 '(scroll-step 4)
 '(send-mail-function 'mailclient-send-it)
 '(sentence-end-double-space nil)
 '(server-use-tcp t)
 '(set-mark-command-repeat-pop t)
 '(shazam-log-file "~/org/songs/shazam.org")
 '(show-paren-context-when-offscreen 'overlay)
 '(speedbar-show-unknown-files t)
 '(split-width-threshold nil)
 '(sr-speedbar-right-side nil)
 '(switch-to-buffer-obey-display-actions t)
 '(text-scale-mode-step 1.05)
 '(tmm-completion-prompt
   "Press the %s to pick up your choice.\12^: Parent menu.  C-g to cancel.\12")
 '(tmm-mid-prompt ": ")
 '(tool-bar-mode nil)
 '(tool-bar-style 'image)
 '(tramp-terminal-type "tramp")
 '(transient-align-variable-pitch t)
 '(transmission-host "192.168.1.207")
 '(transmission-rpc-auth '(:username "transmission" :password "gahgahgah"))
 '(trash-directory "~/.Trash")
 '(triode-dismiss-menu-for-actions t)
 '(use-file-dialog nil)
 '(use-short-answers t)
 '(user-mail-address "kickingvegas@gmail.com")
 '(vc-follow-symlinks nil)
 '(vc-handled-backends '(Git SVN Hg))
 '(vc-make-backup-files nil)
 '(view-read-only t)
 '(warning-suppress-types '((comp)))
 '(wdired-allow-to-change-permissions t)
 '(wgrep-auto-save-buffer t)
 '(window-resize-pixelwise t)
 '(world-clock-list
   '(("Pacific/Honolulu" "Honolulu") ("America/Los_Angeles" "San Francisco")
     ("America/Denver" "Denver") ("America/Chicago" "Chicago")
     ("America/New_York" "New York") ("Europe/London" "London")
     ("Europe/Berlin" "Barcelona • Paris • Berlin") ("Europe/Kiev" "Kyiv")
     ("Asia/Shanghai" "Shanghai") ("Asia/Singapore" "Singapore")
     ("Asia/Tokyo" "Tokyo") ("Asia/Seoul" "Seoul"))))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(default ((((type ns)) (:inherit nil :extend nil :stipple nil :background "textBackgroundColor" :foreground "textColor" :inverse-video nil :box nil :strike-through nil :overline nil :underline nil :slant normal :weight regular :height 151 :width normal :foundry "nil" :family "Menlo")) (((type x pgtk)) (:height 100 :family "Noto Sans Mono"))))
 '(Man-overstrike ((((class color) (background light)) (:inherit bold :foreground "dark slate blue")) (((class color) (background dark)) (:inherit bold :foreground "gold")) (((type tty) (class color)) (:inherit bold :foreground "gold"))))
 '(Man-underline ((((type x ns) (class color) (background light)) (:inherit underline :foreground "magenta")) (((type x ns) (class color) (background dark)) (:inherit underline :foreground "lawn green")) (((type tty) (class color)) (:inherit underline :foreground "lawn green"))))
 '(calendar-today ((t (:foreground "magenta" :underline "dark violet" :height 1.0))))
 '(calendar-weekend-header ((t (:inherit font-lock-comment-face))))
 '(comint-highlight-prompt ((((type x ns) (class color) (background light)) (:inherit minibuffer-prompt :foreground "dark magenta")) (((type x ns) (class color) (background dark)) (:inherit minibuffer-prompt :foreground "tomato")) (((type tty) (class color)) (:foreground "tomato"))))
 '(diff-added ((t (:inherit diff-changed :extend t :background "lawn green"))))
 '(dired-broken-symlink ((((class color)) (:background "red1" :foreground "Orange" :weight bold)) (t (:underline t :slant italic :weight bold))))
 '(elisp-shorthand-font-lock-face ((((type x w32 ns pgtk tty) (class color) (background dark)) (:inherit font-lock-keyword-face :foreground "cyan")) (((type x w32 ns pgtk) (class color) (background light)) (:background "white smoke" :foreground "medium violet red"))))
 '(erc-header-line ((t (:inherit header-line :background "#6c6c6c" :foreground "#FFFFFF"))))
 '(erc-prompt-face ((((type x w32 ns pgtk) (class color) (background light)) (:foreground "black")) (((type x w32 ns pgtk) (class color) (background dark)) (:foreground "lightBlue2" :weight bold)) (((type tty) (class color)) (:foreground "lightBlue2"))))
 '(eshell-prompt ((t (:foreground "#cc33ff" :weight bold))))
 '(fixed-pitch ((((type ns)) (:height 1.0 :family "Menlo")) (((type x pgtk)) (:height 1.0 :family "Noto Sans Mono"))))
 '(font-lock-comment-face ((((type x ns) (class color) (background light)) (:foreground "dim gray")) (((type x ns) (class color) (background dark)) (:foreground "dark gray")) (((type tty) (class color)) (:foreground "medium turquoise"))))
 '(font-lock-constant-face ((t (:height 1.0))))
 '(font-lock-function-name-face ((((type x ns) (class color) (background light)) (:foreground "Blue1")) (((type x ns) (class color) (background dark)) (:foreground "LightSkyBlue")) (((type tty) (class color)) (:foreground "yellow")) (t (:weight bold))))
 '(font-lock-string-face ((((class grayscale) (background light)) (:foreground "DimGray" :slant italic)) (((class grayscale) (background dark)) (:foreground "LightGray" :slant italic)) (((type x w32 ns pgtk) (class color) (min-colors 88) (background light)) (:foreground "VioletRed4")) (((type x w32 ns pgtk) (class color) (min-colors 88) (background dark)) (:foreground "LightSalmon")) (((type tty) (class color) (min-colors 16) (background light)) (:foreground "RosyBrown")) (((type tty) (class color) (min-colors 16) (background dark)) (:foreground "LightSalmon")) (((class color) (min-colors 8)) (:foreground "green")) (t (:slant italic))))
 '(highlight ((((type x ns pgtk) (class color) (background light)) (:background "alice blue")) (((type x ns pgtk) (class color) (background dark)) (:background "gray20")) (((type tty) (class color)) (:background "gray20")) (t (:inverse-video t))))
 '(hl-line ((t (:inherit highlight :extend t))))
 '(ibuffer-title ((t (:inherit fixed-pitch :slant italic))))
 '(magit-section-highlight ((((type x w32 ns haiku) (class color) (background light)) (:extend t :background "grey95")) (((type x w32 ns pgtk) (class color) (background dark)) (:extend t :background "grey20")) (((type tty) (class color)) (:extend t :background "grey20"))))
 '(markdown-code-face ((t (:inherit fixed-pitch :height 0.9))))
 '(markdown-header-delimiter-face ((t (:inherit outline-1))))
 '(markdown-header-face ((t (:inherit outline-1))))
 '(markdown-language-keyword-face ((t (:inherit font-lock-type-face))))
 '(markdown-markup-face ((t (:inherit shadow :slant normal :weight normal))))
 '(menu ((t (:background "#454545" :foreground "#00c7be"))))
 '(minibuffer-prompt ((((type x ns) (class color) (background light)) (:foreground "dark magenta")) (((type x ns) (class color) (background dark)) (:foreground "orange")) (((type tty)) (:foreground "cyan"))))
 '(mode-line ((((type ns) (background light)) (:background "#FF7700" :foreground "gray20" :box (:line-width (5 . 5) :color "#FF7700" :style flat-button) :height 1.0 :family "SF Compact Rounded")) (((type ns) (background dark)) (:background "#0bc9de" :foreground "gray20" :box (:line-width (5 . 5) :color "#0bc9de" :style flat-button) :height 1.0 :family "SF Compact Rounded")) (((type x pgtk) (background light)) (:background "#FF7700" :foreground "gray20" :box (:line-width (2 . 2) :color "#FF7700" :style flat-button) :height 1.0 :family "Latin Modern Sans")) (((type x pgtk) (background dark)) (:background "#0bc9de" :foreground "gray20" :box (:line-width (2 . 2) :color "#0bc9de" :style flat-button) :height 1.0 :family "Latin Modern Sans")) (((type tty)) (:background "#0bc9de" :foreground "gray20"))))
 '(mode-line-inactive ((((type ns) (background light)) (:inherit mode-line :background "#DDDDDD" :foreground "#686868" :box (:line-width (5 . 5) :color "#DDDDDD" :style flat-button))) (((type ns) (background dark)) (:inherit mode-line :background "#333333" :foreground "#686868" :box (:line-width (5 . 5) :color "#333333" :style flat-button))) (((type x pgtk) (background light)) (:inherit mode-line :background "#DDDDDD" :foreground "#686868" :box (:line-width (2 . 2) :color "#DDDDDD" :style flat-button))) (((type x pgtk) (background dark)) (:inherit mode-line :background "#333333" :foreground "#686868" :box (:line-width (2 . 2) :color "#333333" :style flat-button))) (((type tty)) (:background "#333333" :foreground "#686868"))))
 '(org-agenda-diary ((((type x w32 ns pgtk) (class color) (background light)) (:inherit default :background "#D9E7CB" :foreground "#65265C")) (((type x w32 ns pgtk) (class color) (background dark)) (:inherit default :background "#65265C" :foreground "#D9E7CB")) (((class color)) (:inherit default :background "black" :foreground "Magenta"))))
 '(org-agenda-done ((t (:foreground "snow4"))))
 '(org-agenda-structure ((((type x ns) (class color) (background light)) (:foreground "Blue1")) (((type x ns) (class color) (background dark)) (:foreground "LightSkyBlue")) (((type tty) (class color)) (:foreground "light sky blue")) (t (:weight bold))))
 '(org-block ((t (:inherit fixed-pitch :extend t :height 0.85))))
 '(org-block-begin-line ((((type x ns) (class color) (background light)) (:inherit fixed-pitch :extend t :background "gray90" :foreground "gray50")) (((type x ns) (class color) (background dark)) (:inherit fixed-pitch :extend t :background "grey23" :foreground "tomato")) (((type tty)) (:background "grey23" :foreground "tomato"))))
 '(org-block-end-line ((t (:inherit org-block-begin-line))))
 '(org-code ((((type x w32 ns pgtk haiku) (background light)) (:inherit fixed-pitch :background "aliceblue")) (((type x w32 ns pgtk haiku) (background dark)) (:inherit fixed-pitch :background "#272727")) (((type tty)) (:background "slategrey"))))
 '(org-date ((((type x ns) (class color) (background light)) (:foreground "dark violet" :underline t :family "Menlo")) (((type ns) (class color) (background dark)) (:foreground "dark turquoise" :underline t :family "Menlo")) (((type tty) (class color)) (:foreground "dark turquoise" :underline t))))
 '(org-document-info ((((type x w32 ns pgtk) (class color) (background light)) (:foreground "midnight blue")) (((type x w32 ns pgtk) (class color) (background dark)) (:foreground "pale turquoise")) (t nil) (((type tty) (class color)) (:foreground "pale turquoise"))))
 '(org-document-info-keyword ((t (:inherit fixed-pitch))))
 '(org-document-title ((((type x ns) (class color) (background light)) (:foreground "midnight blue" :weight bold)) (((type x ns) (class color) (background dark)) (:foreground "pale turquoise" :weight bold)) (t (:weight bold)) (((type tty) (class color)) (:foreground "pale turquoise"))))
 '(org-formula ((t (:inherit org-table :foreground "Firebrick"))))
 '(org-hide ((((type x ns) (class color) (background light)) (:foreground "white")) (((type x ns) (class color) (background dark)) (:foreground "#171717")) (((type tty) (class color)) (:foreground "#171717"))))
 '(org-meta-line ((((type x ns) (class color) (background dark)) (:inherit fixed-pitch :foreground "deep sky blue")) (((type x ns) (class color) (background light)) (:inherit fixed-pitch :foreground "grey50")) (((type tty) (class color)) (:inherit fixed-pitch :foreground "deep sky blue"))))
 '(org-scheduled ((t (:foreground "#4455ff"))))
 '(org-scheduled-previously ((((type x ns) (class color) (background light)) (:foreground "dark violet" :weight bold)) (((type x ns) (class color) (background dark)) (:foreground "orchid")) (((type tty) (class color)) (:foreground "orchid"))))
 '(org-scheduled-today ((t (:foreground "#cc4499"))))
 '(org-table ((t (:inherit fixed-pitch :height 0.85))))
 '(org-verbatim ((t (:inherit fixed-pitch))))
 '(outline-1 ((((type ns)) (:height 1.1 :family "Futura")) (((type x pgtk)) (:height 1.1 :family "URW Gothic"))))
 '(outline-2 ((t (:inherit outline-1))))
 '(outline-3 ((t (:inherit outline-1))))
 '(outline-4 ((t (:inherit outline-1))))
 '(outline-5 ((t (:inherit outline-1))))
 '(outline-6 ((t (:inherit outline-1))))
 '(outline-7 ((t (:inherit outline-1))))
 '(outline-8 ((t (:inherit outline-1))))
 '(region ((((type x ns) (class color) (background dark)) (:extend t :background "light sky blue" :foreground "black")) (((type x ns) (class color) (background light)) (:extend t :background "light sky blue")) (((type tty) (class color)) (:extend t :background "light sky blue" :foreground "black"))))
 '(secondary-selection ((((class color) (min-colors 88) (background light)) (:extend t :background "yellow1")) (((class color) (min-colors 88) (background dark)) (:extend t :background "gray24")) (((class color) (min-colors 16) (background light)) (:extend t :background "yellow")) (((class color) (min-colors 16) (background dark)) (:extend t :background "gray24")) (((class color) (min-colors 8)) (:extend t :background "cyan" :foreground "black")) (t (:inverse-video t))))
 '(tab-bar ((t (:inherit variable-pitch :background "grey90" :foreground "black" :height 0.75))))
 '(tab-bar-tab ((t (:inherit tab-bar :box (:line-width 1 :color "dim gray")))))
 '(tab-bar-tab-inactive ((t (:inherit tab-bar-tab :background "gainsboro" :foreground "gray62" :box nil))))
 '(tty-menu-disabled-face ((t (:background "#454545" :foreground "lightgray"))))
 '(tty-menu-enabled-face ((t (:background "#454545" :foreground "#00c7be" :weight bold))))
 '(tty-menu-selected-face ((t (:inherit tty-menu-enabled :background "#545454"))))
 '(variable-pitch ((((type ns)) (:height 1.4 :family "Optima")) (((type x pgtk)) (:height 1.4 :family "Linux Biolinum O")))))
