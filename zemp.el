;;; zemp.el --- A simple emacs player   -*- lexical-binding: t; -*-

;; Copyright (C) 2022 GZJ

;; Author: GZJ <gzj00@outlook.com>
;; URL: https://github.com/GZJ/zemp
;; Keywords: music player
;; Version: 1.2.0
;; Package-Requires: ((emacs "30.2"))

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

;; zemp is a minimalist music player.
;; It uses a three-party multimedia player as the backend(default: mplayer), buffer as the frontend, and uses the directory as a playlist to play music.

;;; Code:
;;;; --------------------- require -------------------
(require 'button)
(require 'face-remap)
(require 'filenotify)
(require 'hl-line)
(require 'cl-lib)

;;customize
(defgroup zemp nil
  "zemp group"
  :prefix "zemp-"
  :group 'multimedia
  :group 'applications
  )

(require 'zemp-native-manager)

(declare-function zemp-pause "zemp-player-mplayer" ())
(declare-function zemp-resume "zemp-player-mplayer" ())
(declare-function zemp-player-start "zemp-player-mplayer" (track))
(declare-function zemp-player-send-cmd "zemp-player-mplayer" (cmd))
(defvar-local zemp-path nil)
(defvar zemp-active-buffer nil)
(defvar zemp-current-track nil)
(defvar zemp-current-track-name "")
(defvar zemp-current-track-path "")
(defvar zemp-player-process nil
  "Current playback handle: a native polling timer, external process or nil.")
(declare-function zemp-native--close "zemp-player-native" (timer))
(defvar zemp-player-paused nil)
(defvar zemp-play-mode 'Seq)
(defconst zemp-play-mode-table '((Seq . zemp-play-seq) (Shuffle . zemp-play-shuffle)
                                (Loop . zemp-play-loop) (Repeat . zemp-play-repeat)))
(defvar zemp-player-state nil
  "Latest :position and :duration in seconds, and :volume in percent.")
(defvar-local zemp--track-count 0)

(defface zemp-playing
  '((t (:background "#d3f4d8" :extend t)))
  "Background of the playing track." :group 'zemp)
(defface zemp-paused
  '((t (:background "#fff1bd" :extend t)))
  "Background of the paused track." :group 'zemp)
(defface zemp-cursor
  '((t (:background "#e6e8eb" :extend t)))
  "Background of the cursor line." :group 'zemp)
(defface zemp-favorite
  '((t (:foreground "#ce9200" :weight bold)))
  "Favorite star." :group 'zemp)
(defface zemp-missing
  '((t (:foreground "#888888" :strike-through t)))
  "Track missing from disk." :group 'zemp)
(defface zemp-match
  '((t (:background "#ffe357" :foreground "#222222")))
  "Incremental search match in a playlist." :group 'zemp)

(defvar-local zemp--playing-row nil)
(defvar-local zemp--watch nil)
(defvar-local zemp--header-text "")
(put 'zemp--header-text 'risky-local-variable t)

(defun zemp--header ()
  (let* ((dir (file-name-nondirectory (directory-file-name zemp-path)))
         (count (format "%d %s " zemp--track-count
                        (if (= zemp--track-count 1) "track" "tracks")))
         (room (- (window-body-width) (string-width count) 4)))
    (if (< room 2)
        (concat " " dir)
      (concat " " (propertize (truncate-string-to-width dir room nil nil "…")
                              'face 'bold 'help-echo zemp-path)
              (propertize " " 'display
                          (list 'space :align-to (list '- 'right (string-width count))))
              count))))

(defun zemp--set-header (enabled)
  (setq-local header-line-format
              (when enabled
                '((:eval (progn (setq zemp--header-text (zemp--header))
                                'zemp--header-text)))))
  (force-mode-line-update))

(defcustom zemp-show-header-line t
  "Display directory and track count at the top of each playlist."
  :type 'boolean :group 'zemp
  :set (lambda (symbol value)
         (set-default symbol value)
         (dolist (buf (buffer-list))
           (with-current-buffer buf
             (when (and (eq major-mode 'zemp-mode) zemp-path)
               (zemp--set-header value))))))

(defvar zemp-favorites nil
  "Absolute paths marked as favorites in this Emacs session.")

(defun zemp--decorate (button &optional state)
  "Keep all markers out of the filename text and preserve the button face."
  (let* ((path (button-get button 'url))
         (star (member path zemp-favorites))
         (prefix (pcase state
                   ('zemp-playing "▶")
                   ('zemp-paused "Ⅱ")
                   (_ " "))))
    (overlay-put button 'before-string
                 (concat (if state (propertize prefix 'face state) prefix)
                         (if star (propertize "★" 'face 'zemp-favorite) " ")))
    (overlay-put button 'help-echo path)))

(defun zemp--playing-p ()
  (or (timerp zemp-player-process)
      (and (processp zemp-player-process) (process-live-p zemp-player-process))))

(defun zemp--sync-playing ()
  "Update only the old and new playing rows, independently of point."
  (when (buffer-live-p zemp-active-buffer)
    (with-current-buffer zemp-active-buffer
      (let* ((button zemp-current-track)
             (active (and (overlayp button) (eq (overlay-buffer button) (current-buffer))
                          (zemp--playing-p)))
             (state (and active (if zemp-player-paused 'zemp-paused 'zemp-playing))))
        (when zemp--playing-row
          (when-let ((old (overlay-get zemp--playing-row 'track)))
            (when (overlay-buffer old) (zemp--decorate old)))
          (delete-overlay zemp--playing-row)
          (setq zemp--playing-row nil))
        (when active
          (zemp--decorate button state)
          (setq zemp--playing-row
                (make-overlay (button-start button) (min (point-max) (1+ (button-end button)))))
          (overlay-put zemp--playing-row 'track button)
          (overlay-put zemp--playing-row 'priority -1)
          (overlay-put zemp--playing-row 'face state))))))

(defun zemp-toggle-favorite ()
  "Toggle the star on the current track for this session."
  (interactive)
  (let* ((button (button-at (line-beginning-position)))
         (file (and button (button-get button 'url))))
    (unless (and (derived-mode-p 'zemp-mode) file) (user-error "Select a track"))
    (if (member file zemp-favorites)
        (setq zemp-favorites (delete file zemp-favorites))
      (push file zemp-favorites))
    (zemp--decorate button (and (eq button zemp-current-track) zemp--playing-row
                                (overlay-get zemp--playing-row 'face)))))

(defun zemp--check-file (button)
  (when-let ((file (and button (button-get button 'url))))
    (let ((missing (overlay-get button 'missing)))
      (cond ((file-regular-p file)
             (when missing
               (delete-overlay missing)
               (overlay-put button 'missing nil)))
            ((not missing)
             (setq missing (make-overlay (button-start button) (button-end button)))
             (overlay-put missing 'priority 2)
             (overlay-put missing 'face 'zemp-missing)
             (overlay-put button 'missing missing))))))

(defun zemp--unwatch ()
  (when zemp--watch
    (ignore-errors (file-notify-rm-watch zemp--watch))
    (setq zemp--watch nil)))

(defun zemp--watch-directory ()
  (zemp--unwatch)
  (unless (file-remote-p zemp-path)
    (let ((buf (current-buffer)))
      (setq zemp--watch
            (ignore-errors
              (file-notify-add-watch
               zemp-path '(change)
               (lambda (event)
                 (when (and (buffer-live-p buf)
                            (memq (cadr event) '(deleted created renamed)))
                   (with-current-buffer buf
                     (when (equal (car event) zemp--watch)
                       (dolist (button (zemp--buttons))
                         (when (member (button-get button 'url) (cddr event))
                           (zemp--check-file button)))))))))))))

(defun zemp--cursor-update ()
  (when (and zemp-path (not zemp--watch) (not (file-remote-p zemp-path)))
    (zemp--check-file (button-at (line-beginning-position)))))

(defun zemp--install-view ()
  (setq-local truncate-lines t hl-line-face 'zemp-cursor hl-line-sticky-flag nil)
  (unless (local-variable-p 'zemp--search-faces)
    (setq-local zemp--search-faces
                (mapcar (lambda (face) (face-remap-add-relative face 'zemp-match))
                        '(isearch lazy-highlight
                          swiper-match-face-1 swiper-match-face-2
                          swiper-match-face-3 swiper-match-face-4
                          swiper-background-match-face-1 swiper-background-match-face-2
                          swiper-background-match-face-3 swiper-background-match-face-4))))
  (hl-line-mode 1)
  (zemp--set-header zemp-show-header-line)
  (add-hook 'post-command-hook #'zemp--cursor-update nil t)
  (add-hook 'kill-buffer-hook #'zemp--unwatch nil t)
  (add-hook 'change-major-mode-hook #'zemp--unwatch nil t)
  (zemp--watch-directory)
  (when (eq zemp-active-buffer (current-buffer)) (zemp--sync-playing)))

(defun zemp--report (player key value)
  "Ignore delayed replies from previous tracks."
  (when (eq player zemp-player-process)
    (if (eq key :paused)
        (progn (setq zemp-player-paused value)
               (zemp--sync-playing))
      (setq zemp-player-state (plist-put zemp-player-state key value)))
    (when (buffer-live-p zemp-active-buffer)
      (with-current-buffer zemp-active-buffer (force-mode-line-update)))))

(defun zemp--read-lines (proc text handler)
  "Keep partial replies until a complete line arrives."
  (let ((input (concat (process-get proc 'pending) text)) (start 0))
    (while (string-match "\r?\n" input start)
      (let ((line (substring input start (match-beginning 0))))
        (setq start (match-end 0))
        (funcall handler proc line)))
    (process-put proc 'pending (substring input start))))

(defun zemp-stop ()
  (interactive)
  (let ((proc zemp-player-process))
    (setq zemp-player-process nil zemp-player-paused nil zemp-player-state nil)
    (zemp--sync-playing)
    (force-mode-line-update t)
    (when (timerp proc) (zemp-native--close proc))
    (when (processp proc)
      (when-let ((timer (process-get proc 'status-timer)))
        (cancel-timer timer))
      (when-let ((ipc (process-get proc 'ipc)))
        (when (process-live-p ipc) (delete-process ipc)))
      (set-process-sentinel proc #'ignore)
      (when (process-live-p proc) (delete-process proc))
      (when-let ((socket (process-get proc 'socket)))
        (when (file-exists-p socket) (delete-file socket))))))

(defcustom zemp-player-package "native"
  "Playback backend."
  :type '(choice (const "native") (const "mplayer") (const "mpv") string)
  :set (lambda (symbol value)
         (unless (string-match-p "\\`[[:alnum:]_-]+\\'" value) (user-error "Invalid player"))
         (let ((feature (intern (concat "zemp-player-" value))))
           (unless (locate-library (symbol-name feature)) (user-error "Unknown backend"))
           (zemp-stop)
           (load (symbol-name feature) nil t)
           (set-default symbol value)))
  :group 'zemp)

(defun zemp--send (command)
  (unless (zemp--playing-p)
    (user-error "No playing track"))
  (zemp-player-send-cmd command))

(defun zemp-play (track)
  (interactive "fTrack: ")
  (zemp-stop)
  (unless (derived-mode-p 'zemp-mode)
    (setq zemp-active-buffer nil zemp-current-track nil))
  (setq zemp-player-process (zemp-player-start (expand-file-name track)))
  (when (processp zemp-player-process)
    (set-process-query-on-exit-flag zemp-player-process nil))
  (zemp-play-mode-set zemp-play-mode)
  (message "%s" track))

(defun zemp-toggle ()
  (interactive)
  (if zemp-player-paused (zemp-resume) (zemp-pause))
  (zemp--sync-playing)
  (force-mode-line-update t))

(defconst zemp-version "1.2.0"
  "Version number of zemp.")
;;;; ---------------------mode key map -------------------
;;;;; mode map
(defvar zemp-mode-map nil "Keymap for `zemp-mode'")
(progn
  (setq zemp-mode-map (make-sparse-keymap))
  (define-key zemp-mode-map (kbd "j") 'next-line)
  (define-key zemp-mode-map (kbd "k") 'previous-line)

  (define-key zemp-mode-map (kbd "r") #'zemp-rename-track)
  (define-key zemp-mode-map (kbd "d d") #'zemp-delete-track)
  (define-key zemp-mode-map (kbd "g") 'zemp-playlist-update)
  (define-key zemp-mode-map (kbd "n") 'zemp-playlist-next)
  (define-key zemp-mode-map (kbd "p") 'zemp-playlist-prev)
  (define-key zemp-mode-map (kbd "J") 'zemp-playlist-next)
  (define-key zemp-mode-map (kbd "K") 'zemp-playlist-prev)

  (define-key zemp-mode-map (kbd "s") 'zemp-stop)
  (define-key zemp-mode-map (kbd "SPC") 'zemp-toggle)
  (define-key zemp-mode-map (kbd "-") 'zemp-volumn-decrease)
  (define-key zemp-mode-map (kbd "+") 'zemp-volumn-increase)
  (define-key zemp-mode-map (kbd "<right>") 'zemp-seek-forward)
  (define-key zemp-mode-map (kbd "<left>") 'zemp-seek-back)
  (define-key zemp-mode-map (kbd "l") 'zemp-seek-forward)
  (define-key zemp-mode-map (kbd "h") 'zemp-seek-back)
  )

;;;;; define mode
;;;###autoload
(define-derived-mode zemp-mode nil
  "zemp simple emacs player"
  (use-local-map zemp-mode-map)
  )
;;;; --------------------- function -------------------
(defun zemp-version()
  (interactive)
  (message zemp-version)
  )

(defun zemp-player-packages-list ()
  (let ((package-prefix "zemp-player-")
        (found-packages '()))
    (dolist (dir load-path)
      (when (and dir (file-directory-p dir))
        (dolist (file (directory-files dir nil "^[^.]"))
          (when (and (string-prefix-p package-prefix file)
                     (string-suffix-p ".el" file))
            (let ((package-name (substring file (length package-prefix) -3)))
              (cl-pushnew package-name found-packages :test #'equal))))))
    found-packages))

(defun zemp-player-package-select ()
  (let ((pkgs (zemp-player-packages-list)))
    (if pkgs
        (completing-read "player: " pkgs)
      (error "No package found."))))

(defun zemp-player-package-set ()
  "set zemp player"
  (interactive)
  (let ((pkg (zemp-player-package-select)))
    (customize-set-variable 'zemp-player-package pkg)
    (message "%s" pkg)
    )
  )

(defun zemp--release ()
  (when (eq zemp-active-buffer (current-buffer))
    (zemp-stop)
    (setq zemp-active-buffer nil zemp-current-track nil
          zemp-current-track-name "" zemp-current-track-path "")))

(defun zemp-kill ()
  (interactive)
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (and (derived-mode-p 'zemp-mode) zemp-path) (kill-buffer buf)))))

;;;###autoload
(defun zemp-open-dir (path)
  (interactive "DTrack directory: ")
  (let* ((root (file-name-as-directory (file-truename (expand-file-name path))))
         (existing (cl-find-if (lambda (buf)
                                 (with-current-buffer buf
                                   (and (derived-mode-p 'zemp-mode)
                                        (equal zemp-path root))))
                               (buffer-list))))
    (unless (file-directory-p root) (user-error "Invalid directory"))
    (switch-to-buffer
     (or existing (generate-new-buffer
                   (concat "zemp-" (file-name-nondirectory (directory-file-name root))))))
    (unless existing (zemp-mode))
    (zemp-playlist-init root)
    (current-buffer)))

(defun zemp-playlist-init (path)
  (unless (derived-mode-p 'zemp-mode) (user-error "Not a playlist"))
  (let ((tracks (zemp--audio-files path))
        (old (and (eq zemp-active-buffer (current-buffer)) zemp-current-track
                  (button-get zemp-current-track 'url)))
        (faces (make-hash-table :test 'equal))
        (inhibit-read-only t))
    (dolist (button (zemp--buttons))
      (puthash (button-get button 'url) (overlay-get button 'face) faces))
    (setq-local zemp-path path zemp--track-count (length tracks))
    (add-hook 'kill-buffer-hook #'zemp--release nil t)
    (add-hook 'change-major-mode-hook #'zemp--release nil t)
    (remove-overlays)
    (erase-buffer)
    (dolist (track tracks)
      (let ((button (insert-button (file-name-base track)
                                   'action #'zemp--activate 'url track)))
        (when-let ((face (gethash track faces)))
          (overlay-put button 'face face))
        (zemp--decorate button)
        (when (equal old track) (setq zemp-current-track button)))
      (insert "\n"))
    (when (and old (not (member old tracks))) (zemp--release))
    (goto-char (point-min))
    (set-buffer-modified-p nil)
    (read-only-mode 1)
    (zemp--install-view)
    (zemp-modeline)))

(defun zemp-get-mp3 (path)
  (cl-remove-if-not #'file-regular-p (directory-files path t "\\.[mM][pP]3\\'")))

(defconst zemp--audio-extensions
  '("mp3" "wav" "flac" "webm" "opus" "ogg" "oga" "m4a" "aac" "wma" "mka"))

(defun zemp--audio-file-p (file)
  (and (member (downcase (or (file-name-extension file) "")) zemp--audio-extensions)
       (file-regular-p file)))

(defun zemp--audio-files (path)
  (cl-remove-if-not #'zemp--audio-file-p (directory-files path t)))

(defun zemp--activate (button)
  (let ((file (button-get button 'url)))
    (unless (file-regular-p file)
      (zemp--check-file button)
      (user-error "Missing track: %s" file))
    (zemp-play file)
    (setq zemp-active-buffer (current-buffer) zemp-current-track button
          zemp-current-track-name (file-name-base file)
          zemp-current-track-path (file-name-directory file))
    (zemp--sync-playing)
    (goto-char (button-start button))
    (force-mode-line-update t)))

(defun zemp-playlist-update () (interactive) (zemp-playlist-init zemp-path))

(defun zemp--deletable-track-p (button file)
  "Only accept a regular local track directly in this playlist."
  (and (derived-mode-p 'zemp-mode) zemp-path
       (overlayp button) (eq (overlay-buffer button) (current-buffer))
       (equal file (button-get button 'url))
       (stringp file) (not (file-remote-p file))
       (equal (file-name-directory file) (file-name-as-directory zemp-path))
       (equal (file-truename file) file)
       (not (file-symlink-p file)) (zemp--audio-file-p file)))

(defun zemp--rename-target (file name)
  (let* ((ext (file-name-extension file t))
         (base (if (string-suffix-p ext name t)
                   (substring name 0 (- (length ext))) name)))
    (when (or (string-blank-p base) (member base '("." ".."))
              (not (equal base (string-trim base)))
              (string-match-p "[[:cntrl:]/\\\\:*?\"<>|]" base)
              (string-prefix-p "~" base))
      (user-error "Enter a filename, not a path"))
    (expand-file-name (concat base ext) (file-name-directory file))))

(defun zemp-rename-track ()
  "Rename the file on the cursor line, preserving the original extension."
  (interactive)
  (let* ((button (button-at (line-beginning-position)))
         (file (and button (button-get button 'url))))
    (unless (zemp--deletable-track-p button file)
      (user-error "Select an existing local audio track"))
    (let* ((id (file-attribute-file-identifier (file-attributes file)))
           (name (read-string "New track name: " (file-name-base file)))
           (target (zemp--rename-target file name)))
      (unless (equal file target)
        (unless (and (zemp--deletable-track-p button file)
                     (equal id (file-attribute-file-identifier (file-attributes file))))
          (user-error "Track changed; refresh with g"))
        (when (or (file-exists-p target) (file-symlink-p target)
                  (find-buffer-visiting target))
          (user-error "Target already exists: %s" target))
        (when (find-buffer-visiting file)
          (user-error "Close the buffer visiting this track first"))
        ;; A player may lock the file on Windows.  Do not stop playback
        ;; or touch the playlist unless the filesystem accepts the rename.
        (let ((inhibit-quit t) (inhibit-read-only t)
              (start (button-start button)) (end (button-end button)))
          (rename-file file target)
          (goto-char start)
          (insert (file-name-base target))
          (delete-region (point) (+ (point) (- end start)))
          (move-overlay button start (point))
          (overlay-put button 'url target)
          (when (member file zemp-favorites)
            (setq zemp-favorites (delete file zemp-favorites))
            (cl-pushnew target zemp-favorites :test #'equal))
          (zemp--decorate button)
          (when (eq button zemp-current-track)
            (setq zemp-current-track-name (file-name-base target))
            (zemp--sync-playing))
          (goto-char start)
          (set-buffer-modified-p nil)
          (force-mode-line-update)
          (message "Renamed to %s" (file-name-nondirectory target)))))))

(defun zemp-delete-track ()
  "Confirm before moving the track on the current line to the trash."
  (interactive)
  (let* ((button (button-at (line-beginning-position)))
         (file (and button (button-get button 'url)))
         (use-short-answers nil)
         (use-dialog-box nil))
    (unless (zemp--deletable-track-p button file)
      (user-error "Select an existing local audio track"))
    (let ((id (file-attribute-file-identifier (file-attributes file))))
      (when (yes-or-no-p (format "Move this music file to the trash? %s " file))
        ;; While prompting, a sentinel may advance playback or refresh the list.
        (unless (and (zemp--deletable-track-p button file)
                     (equal id (file-attribute-file-identifier (file-attributes file))))
          (user-error "Track changed; refresh the playlist with g"))
        (when (eq button zemp-current-track) (zemp--release))
        (move-file-to-trash file)
        (when (file-exists-p file) (user-error "Track was not removed"))
        (setq zemp-favorites (delete file zemp-favorites))
        (let ((inhibit-read-only t))
          (goto-char (button-start button))
          (let ((end (button-end button)))
            (delete-overlay button)
            (delete-region (point) (min (point-max) (1+ end))))
          (when (and (eobp) (not (bobp))) (forward-line -1))
          (setq zemp--track-count (max 0 (1- zemp--track-count)))
          (set-buffer-modified-p nil)
          (force-mode-line-update))
        (message "Moved to trash: %s" file)))))

(defun zemp--buttons ()
  (cl-remove-if-not (lambda (o) (overlay-get o 'url))
                    (sort (overlays-in (point-min) (point-max))
                          (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(defun zemp--step (delta &optional wrap)
  (unless (derived-mode-p 'zemp-mode) (user-error "Not a playlist"))
  (let* ((buttons (zemp--buttons))
         (pos (cl-position zemp-current-track buttons))
         (next (if pos (+ pos delta) (if (> delta 0) 0 (1- (length buttons))))))
    (when (and buttons (or wrap (<= 0 next (1- (length buttons)))))
      (button-activate (nth (mod next (length buttons)) buttons)))))

(defun zemp-playlist-prev () (interactive) (zemp--step -1))
(defun zemp-playlist-next () (interactive) (zemp--step 1))

;;;;; modeline
(declare-function zemp-volumn-decrease "zemp-player-mplayer" ())
(declare-function zemp-volumn-increase "zemp-player-mplayer" ())
(declare-function zemp-seek-percent "zemp-player-mplayer" (percent))

(defun zemp--seek-click (event)
  (interactive "e")
  (when-let* ((hit (posn-string (event-start event)))
              (percent (get-text-property (cdr hit) 'zemp-percent (car hit))))
    (zemp-seek-percent percent)))

(defvar zemp-modeline-play-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line down-mouse-1] #'zemp-toggle)
    map))

(defvar zemp-modeline-playmode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line down-mouse-1] #'zemp-play-mode-toggle)
    map))

(defvar zemp--seek-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line down-mouse-1] #'zemp--seek-click)
    map))

(defvar zemp--volume-map
  (let ((map (make-sparse-keymap)))
    (dolist (event '(wheel-up mouse-4))
      (define-key map (vector 'mode-line event) #'zemp-volumn-increase))
    (dolist (event '(wheel-down mouse-5))
      (define-key map (vector 'mode-line event) #'zemp-volumn-decrease))
    map))

(defun zemp--control (label map hint)
  (propertize label 'mouse-face 'mode-line-highlight 'help-echo hint 'keymap map))

(defun zemp--clock (seconds)
  (if (and (numberp seconds) (>= seconds 0))
      (format "%02d:%02d" (/ (floor seconds) 60) (% (floor seconds) 60))
    "--:--"))

(defun zemp--bar (ratio width)
  (let* ((last (1- width))
         (dot (round (* ratio last)))
         (bar (zemp--control (make-string width ?━) zemp--seek-map "Click to seek")))
    (aset bar dot ?●)
    (dotimes (i width)
      (put-text-property i (1+ i) 'zemp-percent (/ (* 100.0 i) last) bar))
    bar))

(defun zemp--playing-line (width)
  "Build a mode line from cached values only.  WIDTH is in columns."
  (let* ((pos (plist-get zemp-player-state :position))
         (duration (plist-get zemp-player-state :duration))
         (volume (plist-get zemp-player-state :volume))
         (ratio (and pos duration (> duration 0) (min 1.0 (max 0.0 (/ (float pos) duration)))))
         (play (zemp--control (if zemp-player-paused "Ⅱ" "▶")
                              zemp-modeline-play-map
                              (concat zemp-current-track-name " — click to pause/resume")))
         (mode (zemp--control (concat " " (symbol-name zemp-play-mode))
                              zemp-modeline-playmode-map "Click to change play mode"))
         (elapsed (concat " " (zemp--clock pos)))
         (clock (if (<= (string-width (concat play mode elapsed)) width)
                    (concat play mode elapsed)
                  (concat play elapsed)))
         (times (concat clock "/" (zemp--clock duration)))
         (pct (if ratio (format " %d%%" (round (* 100 ratio))) ""))
         (vol (if volume
                  (zemp--control (format " Vol %d%%" (round volume))
                                 zemp--volume-map "Scroll to change volume")
                ""))
         (tail (concat pct vol))
         (room (- width (string-width times) 1))
         (size (- room (string-width tail))))
    (cond
     ((and ratio (>= size 3))
      (concat times " " (zemp--bar ratio (min 11 size)) tail))
     ((and ratio (>= (- room (string-width vol)) 5))
      (concat times " " (zemp--bar ratio (min 7 (- room (string-width vol)))) vol))
     ((>= width (string-width (concat times tail))) (concat times tail))
     ((>= width (string-width (concat times pct))) (concat times pct))
     ((>= width (string-width times)) times)
     (t clock))))

(defun zemp--modeline-status (&optional width)
  "Show progress only for the buffer that owns the player."
  (let ((cols (or width (max 1 (- (window-body-width) 2)))))
    (if (and (eq (current-buffer) zemp-active-buffer)
             (zemp--playing-p))
        (zemp--playing-line cols)
      (if (and header-line-format zemp-show-header-line)
          (truncate-string-to-width (concat " " (buffer-name)) cols)
        (let* ((name (if zemp-path
                         (file-name-nondirectory (directory-file-name zemp-path))
                       (buffer-name)))
               (count (format " | %d tracks" zemp--track-count)))
          (if (> cols (+ 5 (string-width count)))
              (concat "♫ " (truncate-string-to-width name (- cols 2 (string-width count))
                                                       nil nil "…") count)
            (truncate-string-to-width name cols)))))))

(defvar-local zemp--display "")
(put 'zemp--display 'risky-local-variable t)

(defun zemp-modeline ()
  ;; Indirect strings keep percent signs literal and preserve mouse bindings.
  (setq-local mode-line-format
              '((:eval (progn (setq zemp--display (zemp--modeline-status))
                              'zemp--display)))))

;;;; --------------- play mode --------------------
;;;;; set play mode
(defun zemp-play-mode-toggle()
  (interactive)
  (let ((seq (cl-position  (assoc zemp-play-mode zemp-play-mode-table) zemp-play-mode-table)))
    (if ( eq (length zemp-play-mode-table) (+ seq 1))
	(setq seq 0)
      (setq seq (+ seq 1))
      )
    (zemp-play-mode-set (car (car (nthcdr seq zemp-play-mode-table))))
    )
  )

(defun zemp-play-mode-seq()
  (interactive)
  (zemp-play-mode-set 'Seq)
  )

(defun zemp-play-mode-loop()
  (interactive)
  (zemp-play-mode-set 'Loop)
  )

(defun zemp-play-mode-shuffle ()
  (interactive)
  (zemp-play-mode-set 'Shuffle)
  )

(defun zemp-play-mode-repeat()
  (interactive)
  (zemp-play-mode-set 'Repeat)
  )

(defun zemp-play-mode-set (mode)
  (setq zemp-play-mode mode)
  (when (and (processp zemp-player-process) (process-live-p zemp-player-process))
    (set-process-sentinel zemp-player-process (cdr (assq mode zemp-play-mode-table))))
  (force-mode-line-update t))

(defun zemp-process-run (process action)
  (when (and (eq process zemp-player-process)
             (or (timerp process)
                 (and (processp process) (memq (process-status process) '(exit signal)))))
    (let ((success (or (timerp process)
                       (and (eq (process-status process) 'exit)
                            (zerop (process-exit-status process))))))
      (zemp-stop)
      (when (and success (buffer-live-p zemp-active-buffer))
        (with-current-buffer zemp-active-buffer
          (when (derived-mode-p 'zemp-mode) (funcall action)))))))

(defun zemp-play-seq (proc _event)
  (zemp-process-run proc #'zemp-playlist-next))
(defun zemp-play-loop (proc _event)
  (zemp-process-run proc (lambda () (zemp--step 1 t))))
(defun zemp-play-shuffle (proc _event)
  (zemp-process-run proc (lambda ()
                          (let ((buttons (zemp--buttons)))
                            (when buttons
                              (button-activate (nth (random (length buttons)) buttons)))))))
(defun zemp-play-repeat (proc _event)
  (zemp-process-run proc (lambda ()
                          (when zemp-current-track (button-activate zemp-current-track)))))

(provide 'zemp)
;;; zemp.el ends here
