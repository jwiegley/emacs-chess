;;; chess-chat.el --- Very much like kibitzing, but not saved.  -*- lexical-binding: t; -*-

;; Copyright (C) 2002, 2014 Free Software Foundation, Inc.

;; Author: John Wiegley <johnw@gnu.org>
;; Maintainer: Mario Lang <mlang@delysid.org>
;; Keywords: games

;; This is free software; you can redistribute it and/or modify it under
;; the terms of the GNU General Public License as published by the Free
;; Software Foundation; either version 3, or (at your option) any later
;; version.
;;
;; This is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
;; for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Press " (or ') on the chessboard to open the *Chat* buffer, type a
;; line and press RET to send it to your opponent.  Lines received from
;; the opponent are prefixed with "> ".

;;; Code:

(require 'chess-module)

(defvar chess-engine-handling-event)

(defvar chess-chat-input-last nil
  "Marker at the start of the line being typed in the chat buffer.")

(make-variable-buffer-local 'chess-chat-input-last)

(defvar chess-chat-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [return] #'chess-chat-send)
    (define-key map [(control ?m)] #'chess-chat-send)
    map)
  "Keymap for `chess-chat-mode'.")

(define-derived-mode chess-chat-mode text-mode "Chat"
  "A mode for chatting with your opponent."
  (set-buffer-modified-p nil)
  ;; The marker must not advance while the user types after it.
  (setq chess-chat-input-last (copy-marker (point-max))))

(defun chess-chat-send ()
  "Send the line being typed to the opponent."
  (interactive)
  (let ((text (replace-regexp-in-string
	       "\\`[ \t\n]+\\|[ \t\n]+\\'" ""
	       (buffer-substring-no-properties
		chess-chat-input-last (point-max)))))
    (goto-char (point-max))
    (insert "\n")
    (set-marker chess-chat-input-last (point-max))
    (set-buffer-modified-p nil)
    (unless (string= text "")
      (chess-game-run-hooks chess-module-game 'chat text))))

(defun chess-chat-handler (_game event &rest args)
  "Handle EVENT for the chat buffer, with ARGS."
  (cond
   ((eq event 'initialize)
    (kill-buffer (current-buffer))
    (set-buffer (generate-new-buffer "*Chat*"))
    (chess-chat-mode)
    t)

   ((eq event 'switch-to-chat)
    (switch-to-buffer-other-window (current-buffer))
    (goto-char (point-max)))

   ;; Only lines coming from the opponent: our own lines are already in
   ;; the buffer.
   ((and (eq event 'chat) chess-engine-handling-event)
    ;; Insert before the line being typed; markers (input start, point,
    ;; window points) advance, so a half-typed line stays at the end.
    (save-excursion
      (goto-char chess-chat-input-last)
      (insert-before-markers "> " (car args) "\n"))
    (display-buffer (current-buffer)))))

(provide 'chess-chat)

;;; chess-chat.el ends here
