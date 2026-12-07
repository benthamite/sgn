;;; sgn-media.el --- Media display and handling for sgn  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Keenan Salandy

;; Author: Keenan Salandy <keenan@salandy.dev>
;; Maintainer: Pablo Stafforini <pablo@stafforini.com>

;; This file is NOT a part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Media for sgn: finding attachment and sticker files, rendering them
;; in chat buffers, opening them, and playing voice notes.
;;
;; The database stores what signal-cli reports about each attachment
;; (its id, type and name), not a path: the path is worked out when
;; the message is drawn, from `sgn-data-directory'.  Stickers are
;; resolved the same way, so a sticker whose pack signal-cli downloads
;; later shows up once it is there.  Files sent from Emacs are
;; referred to by their own path.
;;
;; On macOS, photos are drawn from copies without HDR data, because
;; drawing an HDR photo can crash Emacs inside CoreGraphics.  See
;; `sgn-media--display-file'.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'image)

(declare-function sgn--log "sgn")
(declare-function sgn-chat-schedule-redraw "sgn-chat")

(defvar sgn-data-directory)
(defvar sgn-db-directory)
(defvar sgn-chat-id)

;;;; Customization

(defcustom sgn-image-max-width 300
  "Maximum pixel width for inline images."
  :type 'integer
  :group 'sgn)

(defcustom sgn-sticker-max-width 150
  "Maximum pixel width for sticker images."
  :type 'integer
  :group 'sgn)

(defcustom sgn-enable-animation t
  "If non-nil, animate animated images."
  :type 'boolean
  :group 'sgn)

(defcustom sgn-audio-players
  '(("mpv" "--no-video" "--really-quiet")
    ("ffplay" "-nodisp" "-autoexit" "-loglevel" "quiet")
    ("afplay"))
  "Programs tried, in order, to play voice notes.
Each entry is a program followed by arguments to put before the
file name.  Signal voice notes are AAC audio, which the player
must be able to decode."
  :type '(repeat (cons string (repeat string)))
  :group 'sgn)

;;;; Locating files

(defun sgn-media--attachment-path (id)
  "Return the file signal-cli stored attachment ID in, or nil.
ID comes from the network, so it must name a regular file
directly inside the attachments directory."
  (when (and (stringp id)
             (not (string-match-p "/" id))
             (not (member id '("" "." ".."))))
    (let ((path (expand-file-name
                 id (expand-file-name "attachments" sgn-data-directory))))
      (and (file-regular-p path) path))))

(defun sgn-media-find-sticker (pack-id sticker-id)
  "Return the file of sticker STICKER-ID in pack PACK-ID, or nil."
  (when (and (stringp pack-id) (string-match-p "\\`[0-9a-fA-F]+\\'" pack-id)
             (integerp sticker-id))
    (let* ((pack-dir (expand-file-name pack-id (expand-file-name
                                                "stickers" sgn-data-directory)))
           (manifest (expand-file-name "manifest.json" pack-dir))
           (file (or (sgn-media--manifest-file manifest sticker-id)
                     (number-to-string sticker-id)))
           (path (expand-file-name file pack-dir)))
      (and (file-regular-p path) path))))

(defun sgn-media--manifest-file (manifest sticker-id)
  "Return the file name MANIFEST gives for STICKER-ID, or nil."
  (when (file-readable-p manifest)
    (ignore-errors
      (let* ((json-object-type 'alist)
             (json-array-type 'list)
             (stickers (alist-get 'stickers (json-read-file manifest)))
             (entry (seq-find (lambda (s) (eql (alist-get 'id s) sticker-id))
                              stickers))
             (file (alist-get 'file entry)))
        (and (stringp file) (not (string-match-p "/" file)) file)))))

(defun sgn-media-path (media)
  "Return the file holding MEDIA, a media plist, or nil if absent."
  (cond
   ((plist-get media :local-path)
    (let ((path (plist-get media :local-path)))
      (and (file-regular-p path) path)))
   ((plist-get media :sticker-pack-id)
    (sgn-media-find-sticker (plist-get media :sticker-pack-id)
                            (plist-get media :sticker-id)))
   (t (sgn-media--attachment-path (plist-get media :attachment-id)))))

(defun sgn-media-delete-files (media-list)
  "Delete the attachment files signal-cli stored for MEDIA-LIST.
Files sent from Emacs and stickers are left alone, but the copies
sgn made of them to show are deleted too."
  (dolist (media media-list)
    (when-let* ((path (sgn-media-path media)))
      (sgn-media--delete-copy path))
    (when-let* (((not (plist-get media :local-path)))
                ((not (plist-get media :sticker-pack-id)))
                (path (sgn-media--attachment-path
                       (plist-get media :attachment-id))))
      (condition-case err
          (delete-file path)
        (file-error (sgn--log "Could not delete %s: %S" path err))))))

;;;; Rendering

(defun sgn-media-render (media)
  "Insert a line showing MEDIA, a media plist, at point.
A failure to show it inserts a placeholder rather than an error."
  (condition-case err
      (sgn-media--render media (sgn-media-path media))
    (error
     (sgn--log "Could not render media %S: %S" media err)
     (insert (propertize "  [Media could not be shown]\n"
                         'face 'font-lock-warning-face)))))

(defun sgn-media--render (media path)
  "Insert a line showing MEDIA, whose file is PATH or nil."
  (let ((type (or (plist-get media :content-type) ""))
        (sticker (plist-get media :sticker-pack-id))
        (start (point)))
    (insert "  ")
    (cond
     ((null path)
      (insert (propertize (if sticker "[Sticker]" "[Media not downloaded]")
                          'face 'shadow)))
     ((eql (plist-get media :is-voice) 1)
      (insert (propertize "🎤 Voice note (RET to play)" 'face 'link
                          'sgn-voice-note path)))
     ((or sticker (string-prefix-p "image/" type))
      (unless (sgn-media--insert-image
               path (if sticker sgn-sticker-max-width sgn-image-max-width))
        (insert (propertize (format "[Image: %s]" (sgn-media--name media path))
                            'face 'link))))
     (t
      (insert (propertize (format "[File: %s]" (sgn-media--name media path))
                          'face 'link))))
    (when path
      (put-text-property start (point) 'sgn-media-path path)
      (put-text-property start (point) 'help-echo
                         (format "%s\nRET: open" path)))
    (insert "\n")))

(defun sgn-media--name (media path)
  "Return the name to show for MEDIA, whose file is PATH."
  (or (plist-get media :file-name) (file-name-nondirectory path)))

(defun sgn-media--insert-image (path max-width)
  "Insert the image in PATH no wider than MAX-WIDTH; return non-nil on success."
  (when-let* (((display-images-p))
              (file (sgn-media--display-file path))
              (image (create-image file nil nil :max-width max-width)))
    (insert-image image "[image]")
    (when (and sgn-enable-animation (image-multi-frame-p image))
      (image-animate image nil t))
    t))

;;;; Copies without HDR data

(defvar sgn-media--copy-queue nil
  "Photos waiting to be copied, the one being copied first.")

(defvar sgn-media--copy-failures nil
  "Photos that could not be copied, as (PATH . MODIFICATION-TIME).")

(defvar sgn-media--copy-chats nil
  "IDs of the chats to redraw once `sgn-media--copy-queue' is empty.")

(defun sgn-media--display-file (path)
  "Return the file to draw for the image in PATH, or nil if there is none yet.
On macOS, drawing a photo that carries an HDR gain map can crash
Emacs inside CoreGraphics, so a photo is drawn from a copy without
one.  If the copy does not exist, start making it and arrange for
the current chat to be redrawn when it is ready."
  (cond
   ((not (sgn-media--needs-copy-p path)) path)
   ((sgn-media--copy-current-p path) (sgn-media--copy-file path))
   (t (sgn-media--request-copy path) nil)))

(defun sgn-media--needs-copy-p (path)
  "Return non-nil if the image in PATH must not be drawn directly.
PNG, GIF and WebP files are drawn directly: they carry no gain
map, and a JPEG copy would lose transparency and animation."
  (and (eq system-type 'darwin)
       (executable-find "sips")
       (not (memq (image-type-from-file-header path) '(png gif webp)))))

(defun sgn-media--copy-file (path)
  "Return the name of the copy of the photo in PATH."
  (expand-file-name (concat (sha1 (expand-file-name path)) ".jpg")
                    (expand-file-name "previews" sgn-db-directory)))

(defun sgn-media--copy-current-p (path)
  "Return non-nil if the photo in PATH has a copy at least as new as it."
  (let ((copy (sgn-media--copy-file path)))
    (and (file-exists-p copy)
         (not (file-newer-than-file-p path copy)))))

(defun sgn-media--request-copy (path)
  "Queue the photo in PATH for copying, unless copying it already failed."
  (unless (member (cons path (sgn-media--modification-time path))
                  sgn-media--copy-failures)
    (when (bound-and-true-p sgn-chat-id)
      (cl-pushnew sgn-chat-id sgn-media--copy-chats :test #'equal))
    (unless (member path sgn-media--copy-queue)
      (setq sgn-media--copy-queue (append sgn-media--copy-queue (list path)))
      (unless (cdr sgn-media--copy-queue)
        (sgn-media--copy-next)))))

(defun sgn-media--modification-time (path)
  "Return the modification time of PATH, or nil if it does not exist."
  (file-attribute-modification-time (file-attributes path)))

(defun sgn-media--copy-next ()
  "Copy the first photo in the queue, or redraw the chats if there is none."
  (if sgn-media--copy-queue
      (let ((path (car sgn-media--copy-queue)))
        (condition-case err
            (sgn-media--start-copy path)
          (error (sgn-media--finish-copy path (error-message-string err)))))
    (let ((chats sgn-media--copy-chats))
      (setq sgn-media--copy-chats nil)
      (mapc #'sgn-chat-schedule-redraw chats))))

(defun sgn-media--start-copy (path)
  "Start the process that copies the photo in PATH."
  (let* ((copy (sgn-media--copy-file path))
         (partial (concat copy ".partial"))
         (default-directory (file-name-directory copy)))
    (with-file-modes #o700
      (make-directory default-directory t))
    (make-process
     :name "sgn-copy-photo"
     :command (list "sips" "-s" "format" "jpeg" "-s" "formatOptions" "90"
                    (expand-file-name path) "--out" partial)
     :connection-type 'pipe
     :noquery t
     :sentinel (lambda (process event)
                 (unless (process-live-p process)
                   (sgn-media--finish-copy
                    path
                    (sgn-media--install-copy path partial copy event)))))))

(defun sgn-media--install-copy (path partial copy event)
  "Rename PARTIAL, the finished copy of the photo in PATH, to COPY.
EVENT describes how the copying process ended.  Return nil on
success, or a description of the failure.  If PATH was deleted
meanwhile, delete PARTIAL instead."
  (condition-case err
      (cond
       ((not (file-exists-p path))
        (when (file-exists-p partial) (delete-file partial))
        nil)
       ;; sips exits with 0 even when it cannot read the photo.
       ((not (file-exists-p partial)) (string-trim event))
       (t (set-file-modes partial #o600)
          (rename-file partial copy t)
          nil))
    (file-error (error-message-string err))))

(defun sgn-media--finish-copy (path failure)
  "Take the photo in PATH off the queue and go on to the next.
FAILURE is nil or says why it could not be copied."
  (when failure
    (push (cons path (sgn-media--modification-time path))
          sgn-media--copy-failures)
    (sgn--log "Could not copy photo %s: %s" path failure))
  (setq sgn-media--copy-queue (delete path sgn-media--copy-queue))
  (sgn-media--copy-next))

(defun sgn-media--delete-copy (path)
  "Delete the copy of the photo in PATH, if there is one."
  (let ((copy (sgn-media--copy-file path)))
    (when (file-exists-p copy)
      (condition-case err
          (delete-file copy)
        (file-error (sgn--log "Could not delete %s: %S" copy err))))))

;;;; Opening and playing

(defvar sgn-media--player nil
  "The process playing a voice note, or nil.")

(defun sgn-media-open (path)
  "Open the media file PATH with the system's default application."
  (browse-url-of-file path))

(defun sgn-media-play-audio (path)
  "Play the audio file PATH, or stop the voice note playing.
Pressing it again while it plays stops it."
  (if (process-live-p sgn-media--player)
      (progn (delete-process sgn-media--player)
             (setq sgn-media--player nil)
             (message "Stopped."))
    (let ((player (cl-find-if (lambda (p) (executable-find (car p)))
                              sgn-audio-players)))
      (unless player
        (user-error "No audio player found; see `sgn-audio-players'"))
      (setq sgn-media--player
            (make-process :name "sgn-audio"
                          :command (append player (list path))
                          :noquery t
                          :sentinel #'sgn-media--player-sentinel))
      (message "Playing voice note (RET again to stop)..."))))

(defun sgn-media--player-sentinel (proc _event)
  "Report a failure of the audio player PROC."
  (unless (process-live-p proc)
    (when (and (eq (process-status proc) 'exit)
               (not (zerop (process-exit-status proc))))
      (message "sgn: %s could not play the voice note (exit %d)"
               (car (process-command proc)) (process-exit-status proc)))))

(provide 'sgn-media)
;;; sgn-media.el ends here
