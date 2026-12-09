;;; chess-module.el --- Basic module support code underlying all chess.el modules  -*- lexical-binding: t; -*-

;; Copyright (C) 2002, 2004, 2008, 2014  Free Software Foundation, Inc.

;; Author: John Wiegley <johnw@gnu.org>
;; Keywords: games

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Common infrastructure for chess.el modules (displays, engines, etc.):
;; each module lives in its own buffer and is attached to a chess game.

;;; Code:

(eval-when-compile (require 'cl-lib))

(require 'chess-game)

(defvar-local chess-module-game nil
  "The chess game the module in the current buffer is attached to.")
(defvar-local chess-module-event-handler nil
  "Function called to handle game events for the current module.")
(defvar-local chess-module-leader nil
  "Non-nil if the current module is the leader of its game.
The leader destroys the game when it detaches from it.")

(chess-message-catalog 'english
		       '((no-such-module . "There is no module named '%s'")))

(defmacro chess-with-current-buffer (buffer &rest body)
  "Evaluate BODY in BUFFER, or in the current buffer if BUFFER is nil."
  `(let ((buf ,buffer))
     (if buf
	 (with-current-buffer buf
	   ,@body)
       ,@body)))

(put 'chess-with-current-buffer 'lisp-indent-function 1)

(defun chess-module-create (derived game &optional buffer-name
				    &rest ctor-args)
  "Create a module of type DERIVED attached to GAME and return its buffer.
DERIVED is a feature symbol whose `-handler' function handles events.
The module buffer is named BUFFER-NAME if given.  CTOR-ARGS are passed
to the handler along with the `initialize' event.  Return nil if the
handler declines to initialize."
  (let* ((name (symbol-name derived))
	 handler)
    (unless (and (require derived nil t)
		 (setq handler (intern-soft (concat name "-handler"))))
      (chess-error 'no-such-module name))
    (with-current-buffer (generate-new-buffer (or buffer-name
						  (format " *%s*" name)))
      (if (not (apply handler game 'initialize ctor-args))
	  (ignore
	   (kill-buffer (current-buffer)))
	(add-hook 'kill-buffer-hook #'chess-module-destroy nil t)
	(setq chess-module-event-handler handler)
	(chess-module-set-game* nil game)
	(current-buffer)))))

(defun chess-module-game (module)
  "Return the game MODULE is attached to."
  (chess-with-current-buffer module
			     chess-module-game))

(defun chess-module-game-index (module)
  "Return the current ply index of the game MODULE is attached to."
  (chess-with-current-buffer module
			     (chess-game-index chess-module-game)))

(defun chess-module-detach-game (module)
  "Detach MODULE from its game.
If MODULE is the leader, the game is destroyed as well."
  (chess-with-current-buffer module
			     (chess-game-remove-hook chess-module-game
						     'chess-module-event-handler
						     (or module (current-buffer)))
			     ;; if we are the leader, shutdown the game we were attached to
			     ;; previously
			     (if chess-module-leader
				 (chess-game-run-hooks chess-module-game 'destroy))))

(defun chess-module-set-game (module game &optional no-setup)
  "Copy GAME into the game MODULE is attached to.
If NO-SETUP is non-nil, inhibit the events normally triggered."
  (chess-with-current-buffer module
			     (let ((chess-game-inhibit-events no-setup))
			       (chess-game-copy-game chess-module-game game))))

(defun chess-module-set-game* (module game)
  "Attach MODULE to GAME, detaching it from any previous game."
  (chess-with-current-buffer module
			     (cl-assert game)
			     (if chess-module-game
				 (chess-module-detach-game nil))
			     (setq chess-module-game game)
			     (chess-game-add-hook game 'chess-module-event-handler
						  (or module (current-buffer)))))

(defsubst chess-module-leader-p (module)
  "Return non-nil if MODULE is the leader of its game."
  (chess-with-current-buffer module
			     chess-module-leader))

(defsubst chess-module-set-leader (module)
  "Make MODULE the leader of its game."
  (chess-with-current-buffer module
			     (setq chess-module-leader t)))

(defsubst chess-module-clear-leader (module)
  "Make MODULE no longer the leader of its game."
  (chess-with-current-buffer module
			     (setq chess-module-leader nil)))

(defun chess-module-destroy (&optional module)
  "Detach MODULE from its game and kill its buffer.
MODULE defaults to the current buffer."
  (let ((buf (or module (current-buffer))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
	(remove-hook 'kill-buffer-hook #'chess-module-destroy t)
	(chess-module-detach-game nil))
      (kill-buffer buf))))

(defun chess-module-event-handler (game object event &rest args)
  "Dispatch EVENT with ARGS for GAME to the module in buffer OBJECT.
Destroy the module if EVENT is `destroy'."
  (with-current-buffer object
    (apply chess-module-event-handler game event args)
    (if (eq event 'destroy)
	(chess-module-destroy nil))))

(provide 'chess-module)

;;; chess-module.el ends here
