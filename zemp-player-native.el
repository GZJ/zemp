;;; zemp-player-native.el --- In-process miniaudio backend -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Code:
(declare-function zemp-native--call "ext:zemp-native" (operation value))
(declare-function zemp-stop "zemp" ())
(declare-function zemp--report "zemp" (player key value))
(defvar zemp-active-buffer)
(defvar zemp-player-process)
(defvar zemp-player-state)
(defvar zemp-play-mode)
(defvar zemp-play-mode-table)

(defvar zemp-native-volume 70 "Native playback volume, in percent.")
(require 'zemp-native-manager)

(declare-function zemp-ffmpeg--call "ext:zemp-ffmpeg" (operation value))
(defcustom zemp-native-ffmpeg-fallback t
  "Retry unsupported audio with the optional local FFmpeg module."
  :type 'boolean :group 'zemp)

(defvar zemp-native--decoder 'zemp-native--call)

(defun zemp-native--dispatch (operation value)
  (funcall zemp-native--decoder operation value))

(defun zemp-native--open (track)
  "Try the built-in decoder first for every TRACK, regardless of suffix."
  (setq zemp-native--decoder 'zemp-native--call)
  (condition-case err
      (zemp-native--call 'open track)
    (error
     ;; The pinned 1.2.0 module exposes ma_result_description as an error.
     ;; Do not retry path, device or other initialization failures.
     (unless (and zemp-native-ffmpeg-fallback
                  (member (cadr err) '("Invalid file" "Format not supported"
                                       "No backend" "Not implemented")))
       (signal (car err) (cdr err)))
     (unless (fboundp 'zemp-ffmpeg--call)
       (let ((file (expand-file-name (concat "ffmpeg/zemp-ffmpeg" module-file-suffix)
                                     (zemp-native--root))))
         (unless (file-regular-p file) (signal (car err) (cdr err)))
         (module-load file)))
     (zemp-ffmpeg--call 'open track)
     (setq zemp-native--decoder 'zemp-ffmpeg--call))))

(defun zemp-native--close (timer)
  (cancel-timer timer)
  (zemp-native--dispatch 'close nil)
  (remove-hook 'kill-emacs-hook #'zemp-stop))

(defun zemp-native--status ()
  (pcase-let ((`(,position ,duration ,ended) (zemp-native--dispatch 'status nil)))
    (setq zemp-player-state (list :position position :duration (and (> duration 0) duration)
                                  :volume zemp-native-volume))
    ended))

(defun zemp-native--poll (timer)
  (when (eq timer zemp-player-process)
    (condition-case err
        (if (zemp-native--status)
            (funcall (cdr (assq zemp-play-mode zemp-play-mode-table)) timer "finished")
          (when (buffer-live-p zemp-active-buffer)
            (with-current-buffer zemp-active-buffer (force-mode-line-update))))
      (error
       (when (eq timer zemp-player-process) (zemp-stop))
       (message "Native playback: %s" (error-message-string err))))))

(defun zemp-player-start (track)
  (when (or (file-remote-p track) (not (file-regular-p track)))
    (user-error "Native playback requires a local audio file"))
  (zemp-native--load)
  (let (timer ready)
    (unwind-protect
        (progn
          (zemp-native--open track)
          (zemp-native--dispatch 'volume (/ zemp-native-volume 100.0))
          (zemp-native--dispatch 'start nil)
          (zemp-native--status)
          (setq timer (run-at-time 0.25 0.25 (lambda () (zemp-native--poll timer))))
          (add-hook 'kill-emacs-hook #'zemp-stop)
          (setq ready t)
          timer)
      (unless ready
        (when timer (cancel-timer timer))
        (zemp-native--dispatch 'close nil)))))

(defun zemp-native--check ()
  (unless (timerp zemp-player-process) (user-error "No native track playing")))

(defun zemp-player-send-cmd (cmd)
  (zemp-native--check)
  (zemp-native--dispatch cmd nil))

(defun zemp-pause ()
  (interactive)
  (zemp-player-send-cmd 'pause)
  (zemp--report zemp-player-process :paused t))

(defun zemp-resume ()
  (interactive)
  (zemp-player-send-cmd 'start)
  (zemp--report zemp-player-process :paused nil))

(defun zemp-native--seek (seconds)
  (zemp-native--check)
  (let ((duration (plist-get zemp-player-state :duration)))
    (zemp-native--dispatch 'seek (float (max 0 (min seconds (or duration seconds)))))))

(defun zemp-seek-percent (percent)
  (zemp-native--check)
  (let ((duration (plist-get zemp-player-state :duration)))
    (unless duration (user-error "Unknown track duration"))
    (zemp-native--seek (* duration (/ percent 100.0)))))

(defun zemp-seek-forward ()
  (interactive)
  (zemp-native--seek (+ 10 (or (plist-get zemp-player-state :position) 0))))

(defun zemp-seek-back ()
  (interactive)
  (zemp-native--seek (- (or (plist-get zemp-player-state :position) 0) 10)))

(defun zemp-volumn (num)
  (interactive "nVolume: ")
  (zemp-native--check)
  (let ((volume (min 100 (max 0 num))))
    (zemp-native--dispatch 'volume (/ volume 100.0))
    (setq zemp-native-volume volume)
    (zemp--report zemp-player-process :volume volume)))

(defun zemp-volumn-decrease ()
  (interactive)
  (zemp-volumn (- zemp-native-volume 10)))

(defun zemp-volumn-increase ()
  (interactive)
  (zemp-volumn (+ zemp-native-volume 10)))

(provide 'zemp-player-native)
;;; zemp-player-native.el ends here
