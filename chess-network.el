;;; chess-network.el --- Play against an opponent over the network  -*- lexical-binding: t; -*-

;; Copyright (C) 2002, 2003, 2008  Free Software Foundation, Inc.

;; Author: John Wiegley <johnw@gnu.org>
;; Maintainer: Mario Lang <mlang@delysid.org>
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

;;; Code:

(require 'chess-common)
(require 'chess-fen)

(defvar chess-network-regexp-alist
  (list
   (cons (concat chess-algebraic-regexp "$")
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'move
		     (chess-engine-convert-algebraic (match-string 0))))))
   (cons "chess match\\(\\s-+\\(.+\\)\\)?$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'match
		     (match-string 2)))))
   (cons "fen\\s-+\\(.+\\)"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'setup-pos
		     (chess-engine-convert-fen (match-string 1))))))
   (cons "pgn\\s-+\\(.+\\)"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'setup-game
		     (chess-engine-convert-pgn
		      (chess-network-parse-multiline (match-string 1)))))))
   (cons "pass$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'pass))))
   (cons "quit$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'quit))))
   (cons "resign$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'resign))))
   (cons "draw$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'draw))))
   (cons "abort$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'abort))))
   (cons "takeback\\s-+\\([0-9]+\\)$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'undo
		     (string-to-number (match-string 1))))))
   (cons "accept\\(\\s-+\\(.+\\)\\)?$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'accept
		     (match-string 2)))))
   (cons "decline$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'decline))))
   (cons "retract$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'retract))))
   (cons "illegal$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'illegal))))
   (cons "flag$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'call-flag))))
   (cons "forfeit$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'flag-fell))))
   (cons "kibitz\\s-+\\(.+\\)$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'kibitz
		     (chess-network-parse-multiline (match-string 1))))))
   (cons "chat\\s-+\\(.+\\)$"
	 (function
	  (lambda ()
	    (funcall chess-engine-response-handler 'chat
		     (chess-network-parse-multiline (match-string 1))))))))

(chess-message-catalog 'english
		       '((network-starting  . "Starting network client/server...")
			 (network-waiting   . "Now waiting for your opponent to connect...")
			 (network-hosting   . "Hosting game \"%s\" on port %d, waiting for an opponent to join...")
			 (network-scanning  . "Looking for games on the local network...")
			 (network-no-games  . "No games found on the local network")
			 (network-no-opponent . "No opponent has connected yet")
			 (takeback-sent     . "Sent request to undo %d ply(s) to your opponent")))

(defgroup chess-network nil
  "Play chess against another Emacs over the network."
  :group 'chess)

(defcustom chess-network-lan-port 41234
  "UDP port used to announce and discover games on the local network.
All players on the same network must use the same port."
  :type 'integer
  :group 'chess-network)

(defcustom chess-network-lan-announce-interval 2
  "Seconds between announcements of a hosted game on the local network."
  :type 'number
  :group 'chess-network)

(defcustom chess-network-lan-scan-time 3
  "Seconds to listen for announced games before listing them."
  :type 'number
  :group 'chess-network)

(defconst chess-network-lan-announce-regexp
  "\\`emacs-chess \\([0-9]+\\) \\(.+\\)\n?\\'"
  "Regexp matching a game announcement: port and game name.")

(defun chess-network-flatten-multiline (str)
  (while (string-match "\n" str)
    (setq str (replace-match "\C-k" t t str)))
  str)

(defun chess-network-parse-multiline (str)
  (while (string-match "\C-k" str)
    (setq str (replace-match "\n" t t str)))
  str)

(defvar chess-network-kind)
(make-variable-buffer-local 'chess-network-kind)

(defvar chess-network-announce-process nil
  "UDP process used to announce the game hosted in this buffer.")
(make-variable-buffer-local 'chess-network-announce-process)

(defvar chess-network-announce-timer nil
  "Timer that periodically announces the game hosted in this buffer.")
(make-variable-buffer-local 'chess-network-announce-timer)

(defun chess-network-start-server (port)
  "Listen on PORT for one opponent and return the server process.
PORT may be t to let the system choose a free port.  The connection
of the first opponent becomes `chess-engine-process', see
`chess-network-accept'."
  (make-network-process :name "*chess-network*"
			:buffer (current-buffer)
			:server t
			:family 'ipv4
			:host "0.0.0.0"
			:service port
			:noquery t
			:filter #'chess-engine-filter
			:sentinel #'ignore
			:log #'chess-network-accept))

(defun chess-network-accept (server client _message)
  "Make CLIENT, just accepted by SERVER, the connection to the opponent.
Only one opponent is accepted: SERVER stops listening afterwards."
  (let ((buffer (process-buffer server)))
    (if (not (buffer-live-p buffer))
	(delete-process client)
      (with-current-buffer buffer
	(set-process-buffer client buffer)
	(set-process-sentinel client nil)
	(setq chess-engine-process client)
	(chess-network-stop-announcing)
	(delete-process server)))))

(defun chess-network-start-announcing (name port)
  "Announce the game NAME, listening on PORT, on the local network."
  (let ((proc (make-network-process :name "chess-network-announce"
				    :type 'datagram
				    :family 'ipv4
				    :host "255.255.255.255"
				    :service chess-network-lan-port
				    :coding 'utf-8
				    :noquery t)))
    (set-network-process-option proc :broadcast t)
    (setq chess-network-announce-process proc
	  chess-network-announce-timer
	  (run-at-time 0 chess-network-lan-announce-interval
		       #'chess-network-announce
		       proc (format "emacs-chess %d %s\n" port name)))
    (add-hook 'kill-buffer-hook #'chess-network-stop-announcing nil t)))

(defun chess-network-announce (proc message)
  "Broadcast MESSAGE through PROC, ignoring transient network errors."
  (when (process-live-p proc)
    (ignore-errors
      (process-send-string proc message))))

(defun chess-network-stop-announcing ()
  "Stop announcing the game hosted in the current buffer."
  (when chess-network-announce-timer
    (cancel-timer chess-network-announce-timer)
    (setq chess-network-announce-timer nil))
  (when chess-network-announce-process
    (delete-process chess-network-announce-process)
    (setq chess-network-announce-process nil)))

(defun chess-network-scan ()
  "Listen for games announced on the local network.
Wait `chess-network-lan-scan-time' seconds and return an alist whose
elements look like (LABEL HOST . PORT)."
  (let ((end (+ (float-time) chess-network-lan-scan-time))
	games proc)
    (unwind-protect
	(progn
	  (setq proc
		(make-network-process
		 :name "chess-network-scan"
		 :type 'datagram
		 :server t
		 :family 'ipv4
		 :host "0.0.0.0"
		 :service chess-network-lan-port
		 :reuseaddr t
		 :coding 'utf-8
		 :noquery t
		 :filter
		 (lambda (proc string)
		   (when (string-match chess-network-lan-announce-regexp string)
		     (let* ((port (string-to-number (match-string 1 string)))
			    (name (match-string 2 string))
			    (host (format-network-address
				   (process-datagram-address proc) t))
			    (label (format "%s (%s)" name host)))
		       (unless (assoc label games)
			 (push (cons label (cons host port)) games)))))))
	  (while (< (float-time) end)
	    (accept-process-output proc 0.1)))
      (when proc
	(delete-process proc)))
    (nreverse games)))

(declare-function chess "chess")

;;;###autoload
(defun chess-network-host (name)
  "Host a chess game called NAME on the local network.
The game is announced on the local network until an opponent joins
it with `chess-network-join'."
  (interactive
   (list (read-string (format "Game name (default %s): " chess-full-name)
		      nil nil chess-full-name)))
  (chess 'chess-network nil nil 'host name))

;;;###autoload
(defun chess-network-join ()
  "Join a chess game announced on the local network.
See `chess-network-host' to host one."
  (interactive)
  (chess-message 'network-scanning)
  (let ((games (chess-network-scan)))
    (unless games
      (chess-error 'network-no-games))
    (let ((game (cdr (assoc (completing-read "Join game: " games nil t)
			    games))))
      (chess 'chess-network nil nil 'join (car game) (cdr game)))))

(defun chess-network-handler (game event &rest args)
  "Initialize the network chess engine."
  (unless chess-engine-handling-event
    (cond
     ((eq event 'initialize)
      (pcase args
	(`(host ,name)
	 (let ((server (chess-network-start-server t)))
	   (setq chess-network-kind 'server)
	   (chess-network-start-announcing
	    name (process-contact server :service))
	   (chess-message 'network-hosting
			  name (process-contact server :service))))
	(`(join ,host ,port)
	 (setq chess-engine-process
	       (open-network-stream "*chess-network*" (current-buffer)
				    host port)
	       chess-network-kind 'client))
	(_
	 (let* ((cursor-in-echo-area t)
		(which (read-char "Are you the c)lient or s)erver? ")))
	   (chess-message 'network-starting)
	   (if (eq which ?s)
	       (progn
		 (chess-network-start-server
		  (string-to-number (read-string "Port: ")))
		 (setq chess-network-kind 'server))
	     (setq chess-engine-process
		   (open-network-stream "*chess-network*" (current-buffer)
					(read-string "Host: ")
					(read-string "Port: "))
		   chess-network-kind 'client)))))
      t)

     ((eq event 'ready)			; don't set active yet
      (chess-game-run-hooks game 'announce-autosave)
      (if (eq chess-network-kind 'server)
	  (unless chess-network-announce-process
	    (chess-message 'network-waiting))
	(chess-network-handler game 'match)))

     ((eq event 'setup-pos)
      (chess-engine-send nil (format "fen %s\n"
				     (chess-pos-to-fen (car args)))))

     ((eq event 'setup-game)
      (chess-engine-send nil (format "pgn %s\n"
				     (chess-network-flatten-multiline
				      (chess-game-to-string (car args))))))

     ((eq event 'pass)
      (chess-engine-send nil "pass\n"))

     ((eq event 'busy)
      (chess-engine-send nil "playing\n"))

     ((eq event 'match)
      (setq chess-engine-pending-offer 'match)
      (chess-engine-send nil (format "chess match %s\n" chess-full-name)))

     ((eq event 'draw)
      (if chess-engine-pending-offer
	  (chess-engine-command nil 'retract))
      (setq chess-engine-pending-offer 'draw)
      (chess-engine-send nil "draw\n"))

     ((eq event 'abort)
      (if chess-engine-pending-offer
	  (chess-engine-command nil 'retract))
      (setq chess-engine-pending-offer 'abort)
      (chess-engine-send nil "abort\n"))

     ((eq event 'undo)
      (if chess-engine-pending-offer
	  (chess-engine-command nil 'retract))
      (setq chess-engine-pending-offer 'undo
	    chess-engine-pending-arg (car args))

      (chess-engine-send nil (format "takeback %d\n" (car args)))
      (chess-message 'takeback-sent (car args)))

     ((eq event 'accept)
      (chess-engine-send nil (if (car args)
				 (format "accept %s\n" (car args))
			       "accept\n")))

     ((eq event 'decline)
      (chess-engine-send nil "decline\n"))

     ((eq event 'retract)
      (chess-engine-send nil "retract\n"))

     ((eq event 'illegal)
      (chess-engine-send nil "illegal\n"))

     ((eq event 'call-flag)
      (chess-engine-send nil "flag\n"))

     ((eq event 'kibitz)
      (chess-engine-send nil (format "kibitz %s\n"
				     (chess-network-flatten-multiline
				      (car args)))))

     ((eq event 'chat)
      (chess-engine-send nil (format "chat %s\n"
				     (chess-network-flatten-multiline
				      (car args)))))

     ((eq event 'set-index)
      (chess-engine-send nil (format "index %d\n" (car args))))

     ((eq event 'send)
      (chess-message 'network-no-opponent))

     ((eq event 'flag-fell)
      (chess-engine-send nil "forfeit\n")
      (chess-common-handler game 'flag-fell))

     (t
      (apply 'chess-common-handler game event args)))))

(provide 'chess-network)

;;; chess-network.el ends here
