;;; chess-ics2.el --- ICS2 style chessboard display  -*- lexical-binding: t; -*-
;;
;; Author: Dmitry "Troydm" Geurkov (dgeurkov@gmail.com)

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

;; A chessboard display module based on the ICS1 ASCII display, using
;; Unicode chess symbols and colored squares.

;;; Code:

(require 'chess-display)
(require 'chess-engine)

(defgroup chess-ics2 nil
  "The ICS2 style based on ICS1 ASCII display."
  :group 'chess-display)

(defface chess-ics2-black-face
  '((((class color) (background light))
     (:foreground "Black" :background "color-209"))
    (((class color) (background dark))
     (:foreground "Black" :background "color-209"))
    (t (:bold t)))
  "*The face used for black pieces on the ASCII display."
  :group 'chess-ics2)


(defface chess-ics2-black-face-alt
  '((((class color) (background light))
     (:foreground "Black" :background "color-130"))
    (((class color) (background dark))
     (:foreground "Black" :background "color-130"))
    (t (:bold t)))
  "*The alternative face used for black pieces on the ASCII display."
  :group 'chess-ics2)

(defface chess-ics2-white-face
  '((((class color) (background light))
     (:foreground "White" :background "color-209"))
    (((class color) (background dark))
     (:foreground "White" :background "color-209"))
    (t (:bold t)))
  "*The face used for white pieces on the ASCII display."
  :group 'chess-ics2)

(defface chess-ics2-white-face-alt
  '((((class color) (background light))
     (:foreground "White" :background "color-130"))
    (((class color) (background dark))
     (:foreground "White" :background "color-130"))
    (t (:bold t)))
  "*The alternative face used for white pieces on the ASCII display."
  :group 'chess-ics2)

(defface chess-ics2-highlight-face
  '((((class color) (background light))
     (:foreground "Black" :background "#add8e6"))
    (((class color) (background dark))
     (:foreground "Black" :background "#add8e6")))
  "Face to use for highlighting pieces that have been selected."
  :group 'chess-ics2)

(defcustom chess-ics2-piece-chars
  '((?\040 . ?\040)
    (?k . ?♛)
    (?q . ?♚)
    (?r . ?♜)
    (?b . ?♝)
    (?n . ?♞)
    (?p . ?♟)
    (?K . ?♛)
    (?Q . ?♚)
    (?R . ?♜)
    (?B . ?♝)
    (?N . ?♞)
    (?P . ?♟))
  "*Alist of pieces and their corresponding characters."
  :group 'chess-ics2
  :type '(alist :key-type (character :tag "Internal representation")
		:value-type (character :tag "Printed representation")))


(defcustom chess-ics2-popup-function 'chess-ics2-popup
  "The function used to popup a chess-ics1 display."
  :type 'function
  :group 'chess-ics2)

(defcustom chess-ics2-separate-frame nil
  "If non-nil, display the chessboard in its own frame."
  :type 'boolean
  :group 'chess-ics2)

;;; Code:

(defun chess-ics2-handler (event &rest args)
  "Handle display EVENT with ARGS for the ICS2 display."
  (cond
   ((eq event 'initialize) t)

   ((eq event 'popup)
    (funcall chess-ics2-popup-function))

   ((eq event 'draw)
    (apply #'chess-ics2-draw args))

   ((eq event 'draw-square)
    (apply #'chess-ics2-draw-square args))

   ((eq event 'highlight)
    (apply #'chess-ics2-highlight args))))

(defun chess-ics2-popup ()
  "Pop up the ICS2 display in a window or a separate frame."
  (if chess-ics2-separate-frame
      (chess-display-popup-in-frame 21 43 nil nil t)
    (chess-display-popup-in-window)))


(defsubst chess-ics2-piece-text (piece rank file)
  "Return the display string for PIECE on the square at RANK and FILE.
The string is propertized with a face depending on the square color."
  (let ((p (char-to-string (cdr (assq piece chess-ics2-piece-chars))))
	(a (% (+ rank file) 2)))
    (add-text-properties 0 1 (list 'face (if (> piece ?a)
					     (if (= a 0) 'chess-ics2-black-face
					       'chess-ics2-black-face-alt)
					   (if (= a 0) 'chess-ics2-white-face
					     'chess-ics2-white-face-alt))) p)
    p))

(defun chess-ics2-piece-text-draw (piece rank file)
  "Insert PIECE followed by a blank, for the square at RANK and FILE."
  (insert (chess-ics2-piece-text piece rank file))
  (insert (chess-ics2-piece-text ?  rank file)))

(defsubst chess-ics2-draw-square (pos piece index)
  "Draw PIECE at buffer position POS on an already drawn display.
INDEX is the board index of the square being drawn."
  (save-excursion
    (let ((inhibit-redisplay t))
      (message (concat (int-to-string pos) " " (int-to-string index) " "
                       (char-to-string piece)))
      (if (= (% (+ (/ index 8) pos) 2) 1)
	  (goto-char pos) (goto-char (1- pos)))
      (delete-char 2)
      (insert (chess-ics2-piece-text piece (/ index 8) index))
      (insert (chess-ics2-piece-text ?  (/ index 8) index))
      (add-text-properties pos (point) (list 'chess-coord index)))))

(defun chess-ics2-draw (position perspective)
  "Draw the given POSITION from PERSPECTIVE's point of view.
PERSPECTIVE is t for white or nil for black."
  (let ((inhibit-redisplay t)
	(pos (point)))
    (erase-buffer)
    (let* ((inverted (not perspective))
	   (rank (if inverted 7 0))
	   (file (if inverted 7 0)) _beg)
      (insert "\n\n")
      (while (if inverted (>= rank 0) (< rank 8))
	(while (if inverted (>= file 0) (< file 8))
	  (let ((piece (chess-pos-piece position
					(chess-rf-to-index rank file)))
		begin)
	    (if (= file (if inverted 7 0))
		(insert (format "    %d " (1+ (- 7 rank)))))
	    (setq begin (point))
	    (chess-ics2-piece-text-draw piece rank file)
	    (add-text-properties begin (point)
				 (list 'chess-coord
				       (chess-rf-to-index rank file))))
	  (setq file (if inverted (1- file) (1+ file))))
	(insert "\n")
	(setq file (if inverted 7 0)
	      rank (if inverted (1- rank) (1+ rank))))
      (if inverted
	  (insert "      h g f e d c b a\n\n")
	(insert "      a b c d e f g h\n\n")))
    (set-buffer-modified-p nil)
    (goto-char pos)))

(defun chess-ics2-highlight (index &optional mode)
  "Highlight the square at INDEX according to MODE.
MODE is :selected, :unselected or a color name for
`chess-display-get-face'."
  (let* ((pos (chess-display-index-pos nil index))
         (piece (chess-pos-piece (chess-display-position nil) index))
         (a (% (+ (/ index 8) (% index 8)) 2)))
    (put-text-property pos (save-excursion
			     (goto-char (+ pos 2))
			     (point))
		       'face (cond
			      ((eq mode :selected)
			       'chess-ics2-highlight-face)
			      ((eq mode :unselected)
                               (if (> piece ?a)
                                   (if (= a 0) 'chess-ics2-black-face
                                     'chess-ics2-black-face-alt)
                                 (if (= a 0) 'chess-ics2-white-face
                                   'chess-ics2-white-face-alt)))
			      (t
			       (chess-display-get-face mode))))))

(defun chess-ics2-debug-position (&optional position)
  "Draw POSITION, or the current engine position, in the scratch buffer.
This is a debugging function, and not meant for general use."
  (interactive)
  (let ((pos (or position (chess-engine-position nil))))
    (with-current-buffer (get-buffer-create "*scratch*")
      (chess-ics2-draw pos t)
      (funcall chess-ics2-popup-function))))

(provide 'chess-ics2)

;;; chess-ics2.el ends here
