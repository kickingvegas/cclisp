;;; cc-erc-mode.el --- ERC customization             -*- lexical-binding: t; -*-

;; Copyright (C) 2025, 2026  Charles Choi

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
(require 'bookmark)
(require 'erc-nicks)
(require 'erc-backend)
(require 'goto-addr)
(require 'casual-editkit)

(add-hook 'erc-mode-hook #'goto-address-mode)

(transient-define-prefix casual-erc-tmenu ()
  "Transient menu for ERC."

  ["Casual: ERC"
   ["Channel"
    ("s" "Switch…" erc-switch-to-buffer :transient t)
    ("x" "Clear" erc-kill-input)
    ("a" "BoL" erc-bol)]

   ["Edit"
    ("e" "Edit›" casual-editkit-edit-tmenu)
    ("E" "Emoji & Symbols›" casual-editkit-emoji-symbols-tmenu
     :if-not casual-editkit-buffer-read-only-p)
    ("B" "Bookmarks›" casual-editkit-bookmarks-tmenu)]

   ["Sexp"
    ("m" "Mark" mark-sexp)
    ("c" "Copy" casual-editkit-copy-sexp)
    ("k" "Kill (Cut)" kill-sexp
     :if-not casual-editkit-buffer-read-only-p)]

   [""
    ("t" "Transpose" transpose-sexps
     :if-not casual-editkit-buffer-read-only-p)]]

  [:class transient-row
   ("J" "Jump to Bookmark…" bookmark-jump)
   ("n" "Names" erc-channel-names :transient t)
   ("f" "Toggle Flood" erc-toggle-flood-control :transient t)
   ("b" "Toggle Bufbar" erc-bufbar-mode :transient t)
   ]

  [:class transient-row
   (casual-lib-quit-one)
   ("RET" "Dismiss" transient-quit-all)
   (casual-lib-quit-all)
   ("Q" "Quit" erc-quit-server)])

(defun cc/configure-erc-tty ()
  "Set ERC nickname background to black on TTY."
  (if (not (display-graphic-p))
      (setopt erc-nicks-bg-color "black")))

(keymap-set erc-mode-map "M-m" #'casual-erc-tmenu)
(keymap-set erc-mode-map "C-c m" #'casual-erc-tmenu)
(keymap-set erc-mode-map "C-o" #'casual-erc-tmenu)
(keymap-set erc-mode-map "<f1>" #'erc-switch-to-buffer)

(cc/configure-erc-tty)

(defun cc/redact (str)
  "Redact STR."
  (let* ((first (substring str 0 1))
         (last (substring str -1))
         (count (length str))
         (result (concat first (make-string (- count 2) ?*) last)))
    result))

(defun cc/erc-redact (_ parsed)
  (let* ((msg (erc-response.contents parsed))
         (expletives '("Nigger" "Kike" "Chink" "Fag" "Faggot" "Gook" "Coon")))
    (when (stringp msg)
      (dolist (e expletives)
        (setq msg (replace-regexp-in-string e (cc/redact e) msg)))
      (setf (erc-response.contents parsed) msg)
      nil)))

(add-hook 'erc-server-PRIVMSG-functions #'cc/erc-redact)


;; Edit in Other Window
;; Source copied from Google Search

(defvar-local goog/erc-target-buffer nil
  "The ERC buffer associated with the current compose buffer.")

(define-minor-mode goog/erc-compose-mode
  "Minor mode for drafting an ERC message in a separate window."
  :lighter " ERC-Compose"
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "C-c C-c") #'goog/erc-compose-commit)
            (define-key map (kbd "C-c C-k") #'goog/erc-compose-abort)
            map))

(defun goog/erc-edit-in-other-window ()
  "Edit the current ERC input prompt in a separate window."
  (interactive)
  (unless (derived-mode-p 'erc-mode)
    (user-error "Not in an ERC buffer"))
  (let* ((erc-buf (current-buffer))
         (input (buffer-substring-no-properties erc-input-marker (point-max)))
         (compose-buf (get-buffer-create (format "*ERC Compose: %s*" (buffer-name)))))
    (with-current-buffer compose-buf
      (erase-buffer)
      (insert input)
      (text-mode)
      (goog/erc-compose-mode 1)
      (setq goog/erc-target-buffer erc-buf))
    (pop-to-buffer compose-buf)))

(defun goog/erc-compose-commit ()
  "Insert the composed text back into the ERC buffer and send it.
Amended to cleanup text before entry."
  (interactive)
  (goto-char (point-min))
  (flush-lines "^$")
  (goto-char (point-min))
  (unfill-paragraph nil)
  (let ((text (string-trim (buffer-string)))
        (erc-buf goog/erc-target-buffer))
    (unless (buffer-live-p erc-buf)
      (user-error "Target ERC buffer no longer exists"))
    (quit-window t)
    (with-current-buffer erc-buf
      (delete-region erc-input-marker (point-max))
      (goto-char (point-max))
      (insert text)
      (erc-send-current-line))))

(defun goog/erc-compose-abort ()
  "Cancel editing and discard the compose buffer."
  (interactive)
  (quit-window t))

;; Bind to C-c ' (similar to Org-mode src blocks) in ERC buffers
(with-eval-after-load 'erc
  (define-key erc-mode-map (kbd "C-c '") #'goog/erc-edit-in-other-window))

(provide 'cc-erc-mode)
;;; cc-erc-mode.el ends here
