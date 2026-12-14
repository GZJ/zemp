;;; zemp-player-mplayer.el --- zemp mplayer -*- lexical-binding: t; -*-

;; Copyright (C) 2022 GZJ

;; Author: GZJ <gzj00@outlook.com>
;; Keywords: music player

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

;; zemp mplayer backend.

;;; Code:

(declare-function zemp--send "zemp" (command))
(defvar zemp-player-process)
(defvar zemp-player-paused)

(defun zemp-player-start (track)
  (make-process :name "zemp-mplayer" :connection-type 'pipe
                :command (list "mplayer" "-slave" "-quiet" "-really-quiet" track)))

(defun zemp-player-send-cmd (cmd)
  (process-send-string zemp-player-process cmd))

(defun zemp-resume()
  (interactive)
  (zemp--send "pause\n")
  (setq zemp-player-paused nil)
  )

(defun zemp-pause()
  (interactive)
  (zemp--send "pause\n")
  (setq zemp-player-paused t)
  )

(defun zemp-seek-forward()
  (interactive)
  (zemp--send "seek 10\n")
  )

(defun zemp-seek-back()
  (interactive)
  (zemp--send "seek -10\n")
  )

(defun zemp-volumn (num)
  (interactive "nVolume: ")
  (zemp--send (format "volume %d 1\n" num))
  )

(defun zemp-volumn-decrease ()
  (interactive)
  (zemp--send "volume -10\n")
  )

(defun zemp-volumn-increase ()
  (interactive)
  (zemp--send "volume +10\n")
  )

(provide 'zemp-player-mplayer)
;;; zemp-player-mplayer.el ends here
