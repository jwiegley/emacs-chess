;;; chess-irc.el --- Play chess with another Emacs user over IRC.  -*- lexical-binding: t; -*-

;; Copyright (C) 2014 Free Software Foundation, Inc.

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

;; This module lets two Emacs Chess users play against each other using IRC
;; private messages as the transport layer.  The chess-network protocol
;; (moves, draw offers, takeback requests, etc.) is carried inside PRIVMSG
;; commands, optionally wrapped in CTCP CHESS tags when the remote side uses
;; them.
;;
;; Quick start:
;;
;;   M-x chess-irc
;;
;; You will be prompted for an IRC server, port and nick.  Once connected,
;; either wait for your opponent to send "chess match <name>" via /msg, or
;; call M-x chess-irc-engage to challenge them yourself.
;;
;; Configuration variables:
;;   `chess-irc-server'  -- IRC server hostname (default: irc.libera.chat)
;;   `chess-irc-port'    -- IRC server port (default: 6667)
;;   `chess-irc-nick'    -- IRC nick to use (default: your login name)

;;; Code:

(require 'chess-network)

(defgroup chess-irc nil
  "Use IRC private messages for sending/receiving chess moves."
  :group 'chess-engine)

(defcustom chess-irc-server "irc.libera.chat"
  "The IRC host to connect your chess-irc engine to."
  :type 'string
  :group 'chess-irc)

(defcustom chess-irc-port 6667
  "The port of the IRC host specified by `chess-irc-server'."
  :type 'integer
  :group 'chess-irc)

(defcustom chess-irc-nick (user-login-name)
  "The nick you wish to use for sending/receiving IRC chess moves."
  :type 'string
  :group 'chess-irc)

(chess-message-catalog 'english
		       '((opponent-says  . "Your opponent says: %s")
			 (irc-connecting . "Connecting to IRC server '%s:%d'...")
			 (irc-logging-in . "Connected, now logging in as '%s'...")
			 (irc-waiting    . "Waiting for opponent — send /msg or use `M-x chess-irc-engage'")
			 (irc-challenge  . "IRC nick of user to challenge: ")))

(defvar chess-irc-regexp-alist
  (append chess-network-regexp-alist
	  (list (cons ".+"
		      (function
		       (lambda ()
			 (chess-message 'opponent-says
					(match-string 0))))))))

(defvar chess-irc-process nil)
(defvar chess-irc-engine nil)
(defvar chess-irc-opponent nil)
(defvar chess-irc-working nil)
(defvar chess-irc-last-pos nil)
(defvar chess-irc-use-ctcp nil)

(make-variable-buffer-local 'chess-irc-process)
(make-variable-buffer-local 'chess-irc-engine)
(make-variable-buffer-local 'chess-irc-opponent)
(make-variable-buffer-local 'chess-irc-working)
(make-variable-buffer-local 'chess-irc-last-pos)
(make-variable-buffer-local 'chess-irc-use-ctcp)

(defun chess-irc-handler (game event &rest args)
  "Handle chess engine EVENT for GAME over IRC."
  (unless chess-engine-handling-event
    (cond
     ((eq event 'initialize)
      (set (make-local-variable 'chess-irc-server) chess-irc-server)
      (set (make-local-variable 'chess-irc-port) chess-irc-port)
      (set (make-local-variable 'chess-irc-nick) chess-irc-nick)
      (chess-message 'irc-connecting chess-irc-server chess-irc-port)
      (let ((engine (current-buffer)) proc)
	(with-current-buffer (generate-new-buffer " *chess-irc*")
	  (setq chess-irc-engine engine
		proc (open-network-stream "*chess-irc*" (current-buffer)
					  chess-irc-server chess-irc-port))
	  (chess-message 'irc-logging-in chess-irc-nick)
	  (when (and proc (processp proc)
		     (eq (process-status proc) 'open))
	    (process-send-string proc (format "USER %s 0 * :%s\n"
					      (user-login-name)
					      chess-full-name))
	    (process-send-string proc (format "NICK %s\n" chess-irc-nick))
	    (set-process-filter proc #'chess-irc-filter)
	    (set-process-buffer proc (current-buffer))
	    (set-marker (process-mark proc) (point))
	    (chess-message 'irc-waiting)))
	(setq chess-irc-process proc))
      t)

     ((eq event 'ready)
      (chess-game-run-hooks game 'announce-autosave)
      t)

     ((eq event 'match)
      (setq chess-irc-opponent (read-string (chess-string 'irc-challenge)))
      (chess-network-handler game 'match))

     ((eq event 'destroy)
      (when (and chess-irc-process (processp chess-irc-process)
		 (memq (process-status chess-irc-process) '(run open)))
	(chess-engine-send nil "quit\n")
	(process-send-string chess-irc-process "QUIT :Goodbye\n"))
      (when (and chess-irc-process (processp chess-irc-process)
		 (buffer-live-p (process-buffer chess-irc-process)))
	(kill-buffer (process-buffer chess-irc-process))))

     ((eq event 'send)
      (when (and chess-irc-process chess-irc-opponent)
	(process-send-string chess-irc-process
			     (if chess-irc-use-ctcp
				 (format "PRIVMSG %s :\C-aCHESS %s\C-a\n"
					 chess-irc-opponent (car args))
			       (format "PRIVMSG %s :%s\n"
				       chess-irc-opponent (car args))))))

     (t
      (apply #'chess-network-handler game event args)))))

(defun chess-irc-filter (proc string)
  "Process filter for PROC translating IRC messages into chess-network protocol.
STRING is the newly received text from the IRC server."
  (let ((buf (process-buffer proc)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
	(let ((moving (= (point) (process-mark proc))))
	  (save-excursion
	    (goto-char (process-mark proc))
	    (while (string-match "\r" string)
	      (setq string (replace-match "" t t string)))
	    (insert string)
	    (set-marker (process-mark proc) (point)))
	  (if moving (goto-char (process-mark proc))))
	(unless chess-irc-working
	  (setq chess-irc-working t)
	  (unwind-protect
	      (progn
		(if chess-irc-last-pos
		    (goto-char chess-irc-last-pos)
		  (goto-char (point-min)))
		(beginning-of-line)
		(while (not (eobp))
		  (cond
		   ((looking-at "PING :\\(.+\\)\n")
		    (process-send-string proc
					 (format "PONG :%s\n"
						 (match-string 1))))
		   ((looking-at
		     ":\\([^ \t\n!]+\\)!\\S-+ PRIVMSG \\(\\S-+\\) :\\(\C-aCHESS \\)?\\(.+\\)\C-a?\n")
		    (let ((sender (match-string 1))
			  (target (match-string 2))
			  (ctcp (match-string 3))
			  (msg (match-string 4)))
		      (with-current-buffer chess-irc-engine
			(when (and (string= chess-irc-nick target)
				   (or (null chess-irc-opponent)
				       (string= chess-irc-opponent sender)))
			  (unless chess-irc-opponent
			    (setq chess-irc-opponent sender))
			  (when (and (not chess-irc-use-ctcp)
				     ctcp (> (length ctcp) 0))
			    (setq chess-irc-use-ctcp t))
			  (chess-engine-submit nil (concat msg "\n")))))))
		  (forward-line)))
	    (setq chess-irc-last-pos (point)
		  chess-irc-working nil)))))))

;;;###autoload
(defun chess-irc (&optional server port nick)
  "Start a chess game over IRC.
Connects to SERVER on PORT using NICK, then waits for an opponent
to send a match challenge via /msg, or call `chess-irc-engage' to
challenge someone yourself.

SERVER defaults to `chess-irc-server', PORT to `chess-irc-port',
and NICK to `chess-irc-nick'."
  (interactive
   (list
    (read-string (format "IRC server (default %s): " chess-irc-server)
		 nil nil chess-irc-server)
    (read-number "Port: " chess-irc-port)
    (read-string (format "Nick (default %s): " chess-irc-nick)
		 nil nil chess-irc-nick)))
  (let ((chess-irc-server (or server chess-irc-server))
	(chess-irc-port (or port chess-irc-port))
	(chess-irc-nick (or nick chess-irc-nick)))
    (chess 'chess-irc)))

(defun chess-irc-engage ()
  "Initiate a chess match request with an IRC user.
Prompt for the opponent's IRC nick and send a match challenge.
Can be called from the chessboard display buffer or the engine buffer."
  (interactive)
  (let* ((game (chess-module-game nil))
	 (engine (and game (chess-game-data game 'engine))))
    (if engine
	(chess-engine-command engine 'match)
      (user-error "No chess-irc engine found — run M-x chess-irc first"))))

(provide 'chess-irc)

;;; chess-irc.el ends here
