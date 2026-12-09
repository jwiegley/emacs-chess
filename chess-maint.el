;;; chess-maint.el --- code to help build chess  -*- lexical-binding: t; no-byte-compile: t; -*-

;; Copyright (C) 2008 Free Software Foundation, Inc.

;; Author: John Wiegley <johnw@gnu.org>

;; This program is free software: you can redistribute it and/or modify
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

;; Helpers used when building chess, such as autoload generation.

;;; Code:

(provide 'chess-maint)

(defun chess-generate-autoloads ()
  "Generate the autoloads file named by the next command line argument.
The file name is taken from `command-line-args-left', and the
remaining arguments are processed by `batch-update-autoloads'."
  (interactive)
  (require 'autoload)
  (setq generated-autoload-file
	(expand-file-name (car command-line-args-left)))
  (setq command-line-args-left (cdr command-line-args-left))
  (batch-update-autoloads))

;;; chess-maint.el ends here
