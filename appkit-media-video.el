;;; appkit-media-video.el --- Shared video preview jobs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;; Author: 0WD0 <me@0wd0.com>
;; Maintainer: 0WD0 <me@0wd0.com>
;; Keywords: lisp, extensions
;; URL: https://github.com/emacs-apps/appkit.el

;;; Commentary:

;; Protocol-neutral video preview extraction and static preview decoration.
;; Callers provide playable sources and optional poster inputs; this module
;; extracts JPG posters only and never inspects application protocol payloads.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'svg nil t)
(require 'appkit-media-image)
(require 'appkit-media-source)
(require 'appkit-task-queue)

(defcustom appkit-media-video-preview-concurrency 2
  "Maximum number of simultaneous ffmpeg poster extractions."
  :type 'natnum
  :group 'appkit-media)

(defvar appkit-media--video-preview-queue nil
  "Process-wide queue of active and waiting poster extractions.")

(defvar appkit-media--decoration-cache
  (make-hash-table :test #'equal :weakness 'value)
  "SVG strings shared by live decorated image descriptors.")

(defconst appkit-media--video-input-protocols "file,https,tls,tcp"
  "FFmpeg protocols allowed while extracting media previews.")

(defun appkit-media-video-preview-policy-key ()
  "Return a cache-key fragment for the current video preview policy."
  (format "video-v4:static:%s:%s"
          appkit-media-preview-max-width
          appkit-media-preview-max-height))

(defun appkit-media-cancel-video-preview (key)
  "Cancel the active or waiting video preview owned by opaque KEY, if any."
  (and appkit-media--video-preview-queue
       (appkit-task-queue-cancel-key appkit-media--video-preview-queue key)))

(cl-defun appkit-media-start-video-preview
    (&key key source preview-source cache-base callback file-only offset)
  "Enqueue a static JPG video poster for asynchronous extraction.

KEY is an application-namespaced opaque identity.  A new submission replaces
any previous job with the same key.  SOURCE is a playable file or URL.
PREVIEW-SOURCE optionally supplies a cheaper poster input.  CACHE-BASE is
the output path without an extension.  CALLBACK receives IMAGE and its
TARGET-FILE, or two nil values on failure.  With FILE-ONLY, skip image
construction and pass nil and the completed filename on success.  OFFSET
selects a frame in seconds instead of sampling a representative frame.
Return the process when started immediately, or KEY when queued."
  (when (and offset (not (and (numberp offset) (>= offset 0))))
    (error "Video preview offset must be nonnegative"))
  (unless (functionp callback)
    (error "Video preview callback must be callable"))
  (unless (and key (stringp cache-base) (not (string-empty-p cache-base)))
    (error "Video preview requires key and cache-base"))
  (appkit-media-cancel-video-preview key)
  (let ((ffmpeg (executable-find "ffmpeg"))
        (input (if (appkit-media--local-or-https-source-p preview-source)
                   preview-source source)))
    (if (not (and ffmpeg (appkit-media--local-or-https-source-p input)))
        (funcall callback nil nil)
      (let* ((limit (max 1 appkit-media-video-preview-concurrency))
             (target (concat cache-base ".jpg"))
             (destination (expand-file-name target))
             ;; A waiting job may start in a different buffer.
             (input (if (appkit-media-https-url-p input) input
                      (expand-file-name input)))
             process partial buffer)
        (if appkit-media--video-preview-queue
            (appkit-task-queue-set-limit appkit-media--video-preview-queue limit)
          (setq appkit-media--video-preview-queue
                (appkit-task-queue-create nil limit)))
        (cl-labels
            ((clean ()
               (when (buffer-live-p buffer) (kill-buffer buffer))
               (when partial (ignore-errors (delete-file partial))))
             (cancel ()
               (unwind-protect
                   (when (and (processp process) (process-live-p process))
                     (delete-process process))
                 (clean))))
          (appkit-task-queue-submit
           appkit-media--video-preview-queue key
           (lambda (complete)
             (condition-case err
                 (progn
                   (make-directory (file-name-directory destination) t)
                   (setq partial (make-temp-file (concat destination ".") nil ".jpg")
                         buffer (generate-new-buffer " *appkit-media-video-preview*")
                         process
                         (make-process
                          :name (format "appkit-media-preview-%s"
                                        (substring (md5 (format "%s" key)) 0 8))
                          :buffer buffer :noquery t
                          :command
                          (append (list ffmpeg "-nostdin" "-y" "-loglevel" "error"
                                        "-protocol_whitelist" appkit-media--video-input-protocols)
                                  (when offset (list "-ss" (number-to-string offset)))
                                  (list "-i" input "-vf"
                                        (concat (unless offset "thumbnail=24,")
                                                "scale=960:-2:force_original_aspect_ratio=decrease")
                                        "-frames:v" "1" partial))
                          :sentinel
                          (lambda (proc _event)
                            (when (memq (process-status proc) '(exit signal))
                              (funcall complete (zerop (process-exit-status proc)))))))
                   ;; Some implementations finish before returning the process.
                   (when (memq (process-status process) '(exit signal))
                     (funcall complete (zerop (process-exit-status process))))
                   #'cancel)
               (error (clean) (funcall complete nil) nil)
               (quit (clean) (signal (car err) (cdr err)))))
           :finish
           (lambda (success)
             (unwind-protect
                 (if (and success (file-regular-p partial)
                          (let ((header (appkit-media-image-probe partial t)))
                            (and (eq (plist-get header :type) 'jpeg)
                                 (plist-get header :width) (plist-get header :height)))
                          (ignore-errors (rename-file partial destination t) t))
                     (funcall callback
                              (unless file-only
                                (appkit-media-preview-image-from-file destination))
                              target)
                   (funcall callback nil nil))
               (clean)))))
        (or process key)))))

(defun appkit-media-clear-decoration-cache (&optional namespace)
  "Clear decorated video previews owned by NAMESPACE.

When NAMESPACE is nil, clear every decorated preview."
  (if (null namespace)
      (clrhash appkit-media--decoration-cache)
    (let (keys)
      (maphash
       (lambda (key _image)
         (when (equal namespace (car-safe key))
           (push key keys)))
       appkit-media--decoration-cache)
      (dolist (key keys)
        (remhash key appkit-media--decoration-cache)))))

(defun appkit-media--decoration-source-key (properties)
  "Return the versioned file or typed image data in PROPERTIES."
  (cond
   ((plist-get properties :appkit-media-poster-layout)
    (list 'poster (plist-get properties :appkit-media-poster-layout)
          (plist-get properties :base-uri) (plist-get properties :appkit-media-file-version)))
   ((plist-get properties :file)
    (when-let* ((version (appkit-media-file-version (plist-get properties :file))))
      (cons 'file (cons (file-truename (car version)) (cdr version)))))
   ((plist-get properties :data)
    (list 'data (plist-get properties :data) (plist-get properties :type)))))

(defun appkit-media--decoration-svg (image source size filter overlay dim play-icon)
  "Render IMAGE from SOURCE at SIZE with FILTER, OVERLAY, DIM and PLAY-ICON."
  (let* ((file-p (eq (car source) 'file))
         (input (cadr source))
         (mime (if file-p (appkit-media-image-mime-type input)
                 (appkit-media-image-type-mime (nth 2 source))))
         (size (or size (ignore-errors (image-size image t (selected-frame))))))
    (when (and (or mime (eq (car source) 'poster)) size)
      (let* ((width (max 1 (round (car size))))
             (height (max 1 (round (cdr size))))
             (svg (svg-create width height))
             (ref (and filter (funcall filter svg width height))))
        (let ((attrs (append (list :x 0 :y 0 :width width :height height)
                             (and ref (list :filter ref)))))
          (pcase (car source)
            ('poster
             (let ((box (apply #'svg-node svg 'svg
                               :viewBox (format "0 0 %s %s" (nth 1 input) (nth 2 input))
                               attrs)))
               (apply #'appkit-media--draw-raster-poster box input)))
            ('file
             (apply #'svg-embed-base-uri-image svg
                    (url-hexify-string (file-name-nondirectory input)) attrs))
            ('data (apply #'svg-embed svg input mime t attrs))))
        (when (and (numberp dim) (> dim 0))
          (svg-rectangle svg 0 0 width height :fill "#000000" :fill-opacity dim))
        (when play-icon (appkit-media-append-video-play-icon svg width height))
        (when overlay (funcall overlay svg width height))
        (with-temp-buffer (svg-print svg) (buffer-string))))))

(cl-defun appkit-media-decorate-preview-image
    (image &key namespace play-icon dim-opacity filter-function
           overlay-function style-key poster-only)
  "Return a fresh descriptor displaying IMAGE with SVG decoration.
NAMESPACE scopes cache eviction.  PLAY-ICON draws the shared video marker.
DIM-OPACITY darkens the embedded source.  FILTER-FUNCTION receives SVG, WIDTH
and HEIGHT before embedding, and returns an SVG filter reference.
OVERLAY-FUNCTION receives the same arguments after embedding.  STYLE-KEY
identifies the appearance of these functions; omit it to disable their cache.
POSTER-ONLY drops playback and slot metadata, e.g. for an unrevealed spoiler."
  (when-let* (((eq (car-safe image) 'image))
              ((image-type-available-p 'svg))
              (props (cdr image))
              (source (appkit-media--decoration-source-key props))
              ((fboundp (if (eq (car source) 'data) 'svg-embed 'svg-embed-base-uri-image))))
    (let* ((fitted (plist-get props :appkit-media-preview-size))
           (layout (plist-get props :appkit-media-poster-layout))
           (size (or (and fitted (appkit-media-preview-display-size fitted))
                     ;; Crop and circle SVGs carry their authored pixel budget.
                     ;; Reuse it while their explicit sizing still matches.
                     (and layout (= (or (plist-get props :scale) 1) 1)
                          (equal (plist-get props :height) (nth 2 layout))
                          (or (null (plist-get props :width))
                              (equal (plist-get props :width) (nth 1 layout)))
                          (not (cl-some (lambda (p) (plist-get props p))
                                        '(:rotation :crop :max-width :max-height :relief :margin)))
                          (cons (nth 1 layout) (nth 2 layout)))))
           ;; External descriptors may have no fitted dimensions.  Look up
           ;; their geometry inputs before asking Emacs to measure on a miss.
           (geometry (or size
                         (list 'measure
                               (mapcar (lambda (p) (plist-get props p))
                                       '(:height :width :max-height :max-width
                                         :scale :rotation :crop :margin :relief
                                         :index))
                               (appkit-geometry-column-pixel-width)
                               (appkit-geometry-default-line-pixel-height)
                               (image-compute-scaling-factor))))
           (key (and (or style-key (not (or filter-function overlay-function)))
                     (list namespace source geometry style-key dim-opacity
                           (and play-icon
                                (list appkit-media-video-play-icon-radius-divisor
                                      appkit-media-video-play-icon-circle-opacity
                                      appkit-media-video-play-icon-triangle-opacity)))))
           (data (or (and key (gethash key appkit-media--decoration-cache))
                     (when-let* ((svg (appkit-media--decoration-svg
                                       image source size filter-function
                                       overlay-function dim-opacity play-icon)))
                       (when key (puthash key svg appkit-media--decoration-cache))
                       svg))))
      (when data
        (let (display)
          (dolist (p '(:base-uri :appkit-media-file-version :height :width :max-height :max-width :scale :ascent :mask
                       :appkit-media-preview-size :appkit-media-nslices))
            (when (plist-member props p)
              (setq display (plist-put display p (plist-get props p)))))
          (when (eq (car source) 'file)
            (setf (plist-get display :base-uri) (appkit-media--svg-base-uri (cadr source))
                  (plist-get display :appkit-media-file-version) (cdr source)))
          (appkit-media--bind-image
           (apply #'create-image data 'svg t display)
           ;; A flattened SVG has no per-item track hotspots.
           (when-let* (((not poster-only))
                       (binding (appkit-media--image-binding image)))
             (appkit-media--image-binding-create
              :playback (appkit-media--image-binding-playback binding)
              :slot-key (appkit-media--image-binding-slot-key binding)))))))))

(provide 'appkit-media-video)

;;; appkit-media-video.el ends here
