;;; zemp-ffmpeg-manager.el --- Optional verified decoder -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Code:
(require 'zemp-native-manager)

(defconst zemp-ffmpeg--version "1.0.0")
(defconst zemp-ffmpeg--runtime "ffmpeg-9.1-full_build-shared")
(defconst zemp-ffmpeg--archive-hash
  "d010a19b78d5eae62dca8d4c7f195acd56dae8ed6fb85f72821edd9437da2898")
(defconst zemp-ffmpeg--modules
  '(("zemp-ffmpeg.dll" . "eedb7d7aca6778f531d544c2a76ee05e01626bc5d9dcab408e5b2615f5029f61")
    ("zemp-ffmpeg-core.dll" . "c2185d5c13223d095ce008f1268ed6e9133e4bd857b3a2de78d53ea622514ff2")))
(defconst zemp-ffmpeg--libraries
  '(("avcodec-63.dll" . "681867c13355a458bfed0cd0308811947dbf7c0966980da8bf6fc1d8e3bb3c12")
    ("avformat-63.dll" . "cb0b375e21ac951f459ab6a537e9650c8f564c6ca2800604b954a8d33a3092a8")
    ("avutil-61.dll" . "9f1310551040599ff02ffac0bfb8dfd64c39a418bf88fb4a023605169da9a36a")
    ("swresample-7.dll" . "cb84faa87156cb6bed9eaf808057f26bfa075728488af498876ecc1d6a861847")))

(defun zemp-ffmpeg--supported-p ()
  (and (eq system-type 'windows-nt)
       (string-match-p "\\`\\(?:x86_64\\|amd64\\)-" system-configuration)))

(defun zemp-ffmpeg--target ()
  (expand-file-name (concat "ffmpeg-v" zemp-ffmpeg--version) (zemp-native--root)))

(defun zemp-ffmpeg--check (dir)
  "Validate all executable files in DIR before loading the extension."
  (let ((assets (append zemp-ffmpeg--modules zemp-ffmpeg--libraries)))
    (when (or (file-symlink-p dir)
              (seq-difference (directory-files dir nil directory-files-no-dot-files-regexp)
                              (mapcar #'car assets) #'equal))
      (user-error "Unexpected files in Zemp FFmpeg directory %s" dir))
    (dolist (asset assets)
      (let ((file (expand-file-name (car asset) dir)))
        (unless (and (file-regular-p file) (not (file-symlink-p file))
                     (equal (zemp-native--hash file) (cdr asset)))
          (user-error "Zemp FFmpeg verification failed for %s" file)))))
  (expand-file-name "zemp-ffmpeg.dll" dir))

(defun zemp-ffmpeg--download (dir)
  "Populate an empty staging directory DIR using only pinned assets."
  (let ((tar (or (executable-find "tar.exe") (user-error "Windows tar.exe required")))
        (zip (expand-file-name "runtime.zip" dir)))
    (dolist (asset zemp-ffmpeg--modules)
      (zemp-native--store
       (expand-file-name (car asset) dir) (cdr asset)
       (lambda (tmp)
         (zemp-native--fetch
          (format "https://github.com/GZJ/zemp/releases/download/ffmpeg-v%s/%s"
                  zemp-ffmpeg--version (car asset)) tmp))))
    (message "Downloading FFmpeg 9.1 runtime (100 MiB)...")
    (zemp-native--store
     zip zemp-ffmpeg--archive-hash
     (lambda (tmp)
       (zemp-native--fetch
        (concat "https://github.com/GyanD/codexffmpeg/releases/download/9.1/"
                zemp-ffmpeg--runtime ".zip") tmp t)))
    (unless (eq 0 (apply #'call-process tar nil nil nil "-xf" zip "-C" dir
                         "--strip-components" "2"
                         (mapcar (lambda (entry)
                                   (concat zemp-ffmpeg--runtime "/bin/" (car entry)))
                                 zemp-ffmpeg--libraries)))
      (user-error "Could not unpack FFmpeg with Windows tar.exe"))
    (delete-file zip)))

(defun zemp-ffmpeg--install (&optional automatic)
  "Install into a new version directory.  AUTOMATIC respects native settings."
  (unless (zemp-ffmpeg--supported-p)
    (user-error "No prebuilt Zemp FFmpeg extension for %s" system-configuration))
  (when zemp-native--busy (user-error "Zemp installation already in progress"))
  (let* ((zemp-native--busy t)
         (root (zemp-native--root))
         (target (zemp-ffmpeg--target))
         (consent (expand-file-name "ffmpeg-approved" root))
         (approved (file-regular-p consent)))
    (if (file-exists-p target)
        (zemp-ffmpeg--check target)
      (when (and automatic (not (if approved zemp-native-auto-update
                                  zemp-native-auto-install)))
        (user-error "Run M-x zemp-ffmpeg-install to enable FFmpeg playback"))
      (unless (or approved
                  (and (not noninteractive)
                       (yes-or-no-p
                        "Download and run Zemp FFmpeg from GZJ/zemp and GyanD/codexffmpeg (~101 MiB), including future pinned updates when enabled? ")))
        (user-error "FFmpeg installation declined"))
      (make-directory root t)
      (let ((stage (make-temp-file (expand-file-name ".ffmpeg-" root) t)))
        (unwind-protect
            (progn
              (zemp-ffmpeg--download stage)
              (zemp-ffmpeg--check stage)
              (rename-file stage target)
              (unless approved (write-region "approved\n" nil consent nil 'silent))
              (expand-file-name "zemp-ffmpeg.dll" target))
          (when (file-directory-p stage) (delete-directory stage t)))))))

(defun zemp-ffmpeg--resolve ()
  "Prefer managed versions after opt-in, preserving local builds elsewhere."
  (let* ((root (zemp-native--root))
         (local (expand-file-name (concat "ffmpeg/zemp-ffmpeg" module-file-suffix) root)))
    (cond ((and (zemp-ffmpeg--supported-p)
                (or (file-exists-p (zemp-ffmpeg--target))
                    (file-regular-p (expand-file-name "ffmpeg-approved" root))))
           (zemp-ffmpeg--install t))
          ((file-regular-p local) local)
          ((zemp-ffmpeg--supported-p) (zemp-ffmpeg--install t)))))

;;;###autoload
(defun zemp-ffmpeg-install ()
  "Install or verify the pinned optional extension for this platform."
  (interactive)
  (message "Zemp FFmpeg ready: %s%s" (zemp-ffmpeg--install)
           (if (fboundp 'zemp-ffmpeg--call) " (restart Emacs to switch)" "")))

(provide 'zemp-ffmpeg-manager)
;;; zemp-ffmpeg-manager.el ends here
