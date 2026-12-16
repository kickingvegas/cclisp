;;; cc-symbol.el --- Bracket Functions              -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Charles Choi

;; Author: Charles Choi <kickingvegas@gmail.com>
;; Keywords: tools

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;

;;; Code:
(require 'seq)
(require 'map)
(require 'org)

(defvar cc-symbol-delimiters '((markdown-code . (?` ?`))
                               (double-quotes . (?\" ?\"))
                               (single-quotes . (?' ?'))
                               (curly-double-quotes . (?“ ?”))
                               (curly-single-quotes . (?‘ ?’))
                               (org-code . (?~ ?~))
                               (org-verbatim . (?= ?=))
                               (org-bold . (?* ?*))
                               (org-italic . (?/ ?/))
                               (elisp . (?` ?'))))

(defun cc/symbol-delimiter-change ()
  "Change delimiters surrounding symbol.

Changes delimiters surrounding symbol to choices defined in
`cc-symbol-delimiters'.

TODO: Need to handle Org mode for elisp variable."
  (interactive)
  (let* ((target (completing-read "Syntax/Style: "
                                  (map-keys cc-symbol-delimiters) nil t))
         (delimiters (map-elt cc-symbol-delimiters (intern target)))
         (thang (thing-at-point 'symbol))
         (bounds (bounds-of-thing-at-point 'symbol))
         (start (car bounds))
         (end (cdr bounds))
         (sym (substring-no-properties thang))

         (first-char (aref sym 0))
         (last-char (aref sym (1- (length sym))))
         (last-char-period-p (eq last-char ?.))
         (last-char (if last-char-period-p
                        (aref sym (- (length sym) 2))
                      last-char))

         (target-delim (list first-char last-char))
         (is-delim (seq-contains-p (map-values cc-symbol-delimiters)
                                   target-delim
                                   #'equal)))

    (if is-delim
        (let* ((new-text (concat (char-to-string (car delimiters))
                                 (substring sym 1 (if last-char-period-p
                                                      -2
                                                    -1))
                                 (char-to-string (car (last delimiters)))))
               (new-text (if last-char-period-p
                             (concat new-text ".")
                           new-text)))

          (replace-string-in-region sym new-text start end))

      (let* ((cb (char-before start)) ;; TODO: bounds check
             (ce (char-after end)) ;; TODO: bounds check
             (old-text (concat (char-to-string cb) sym (char-to-string ce)))

             (new-text (concat (char-to-string (car delimiters))
                               sym
                               (char-to-string (car (last delimiters))))))
        (replace-string-in-region old-text new-text (- start 1) (+ end 1))))
    (forward-char 1)))

(defun cc/symbol-elisp-to-org-code ()
  "Change delimiters for Elisp symbol to Org code."
  (interactive nil org-mode)
  (if-let* ((thang (thing-at-point 'symbol))
            (bounds (bounds-of-thing-at-point 'symbol))
            (start (car bounds))
            (end (cdr bounds))
            (sym (substring-no-properties thang))
            (pat "\\([[:word:]-_]*\\)'")
            (pat-match (string-match-p pat sym))
            (start (if (and (eq pat-match 0)
                            (eq (char-before start) ?`))
                       (1- start)
                     start))
            (stripped-sym (replace-regexp-in-string pat "\\1" sym))
            (new-text (format "~%s~" stripped-sym)))

      (replace-string-in-region (concat "`" sym) new-text start end)
    (user-error "Not an elisp variable")))


(provide 'cc-symbol)
;;; cc-symbol.el ends here
