;;; appkit-media-image.el --- Shared inline image rendering  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;; Author: 0WD0 <me@0wd0.com>
;; Maintainer: 0WD0 <me@0wd0.com>
;; Keywords: lisp, extensions
;; URL: https://github.com/emacs-apps/appkit.el

;;; Commentary:

;; Protocol-neutral image primitives for stateful chat applications.  This
;; module owns preview sizing, vertical image slices, prepared playback data,
;; and image-byte format detection.  Cacheable previews come from
;; `appkit-media-preview-image-from-file'; display goes through
;; `appkit-media-insert-image-slices' or `appkit-media-image-slice-rows'.
;; Backend payloads remain application concerns; `appkit-media-resource'
;; owns resource acquisition and caching.

;;; Code:

(require 'cl-lib)
(require 'image)
(require 'pcase)
(require 'seq)
(require 'svg nil t)
(require 'url-util)
(require 'appkit-core)
(require 'appkit-geometry)
(require 'appkit-media-card)
(require 'appkit-media-playback)
(require 'appkit-ui)
(require 'video-source)

(declare-function video-canvas-copy "video-runtime" (image))
(declare-function video-native-canvas-copy "video-module" (source destination))
(declare-function video-canvas-create "video-runtime" (width height &optional background))
(declare-function video-background-color "video-runtime" (&optional buffer position window))
(declare-function video-native-canvas-fill "video-module"
                  (image width height x y fill-width fill-height color))
(declare-function canvas-refresh "canvas" (image))
(declare-function video-session-create "video-runtime" (source &rest args))
(declare-function video-session-player "video-runtime" (session))
(declare-function video-session-close "video-runtime" (session))
(declare-function video-session-inline-create "video-inline" (session width height &rest args))
(declare-function video-inline-prepare "video-inline" (inline))
(declare-function appkit-media--inline-prune "appkit-media-inline" (&optional force))
(declare-function appkit-media--inline-release-parked "appkit-media-inline" ())

(autoload 'appkit-media-inline-mount "appkit-media-inline"
  "Mount prepared media between START and END." nil)

(defun appkit-media--render-complete (owner start end success)
  "Reconcile OWNER's final media spans and release unclaimed instances.
A failed render never starts presentation of partial output.  Cleanup also
runs when mounting or relayout of a replacement occurrence fails."
  (unwind-protect
      (cond
       ((not success)
        (when (featurep 'appkit-media-inline)
          (appkit-media--inline-prune t)))
       ((or (featurep 'appkit-media-inline)
            (text-property-not-all start end 'appkit-media-occurrence nil))
        (appkit-media-inline-mount start end owner)))
    (when (featurep 'appkit-media-inline)
      (appkit-media--inline-release-parked))))

(defgroup appkit-media nil
  "Media rendering primitives for Appkit applications."
  :group 'appkit)

(defcustom appkit-media-video-play-icon-radius-divisor 8.0
  "Preview-height divisor used to derive the video play icon radius."
  :type 'number
  :group 'appkit-media)

(defcustom appkit-media-video-play-icon-circle-opacity 0.65
  "Opacity used for the black video play icon circle."
  :type 'number
  :group 'appkit-media)

(defcustom appkit-media-video-play-icon-triangle-opacity 0.65
  "Opacity used for the white video play icon triangle."
  :type 'number
  :group 'appkit-media)

(defcustom appkit-media-inline-animation-enabled t
  "When non-nil, autoplay visible eligible images through video.el Canvas."
  :type 'boolean
  :group 'appkit-media)

(defcustom appkit-media-preview-max-width 460
  "Default maximum pixel width for inline image previews."
  :type 'integer
  :group 'appkit-media)

(defcustom appkit-media-preview-max-height 360
  "Default maximum pixel height for inline image previews."
  :type 'integer
  :group 'appkit-media)

(defun appkit-media-inline-image-rendering-available-p (&optional frame)
  "Return non-nil when FRAME can render inline images.

FRAME defaults to the selected frame.  This query never selects FRAME."
  (and (or (null frame) (frame-live-p frame))
       (display-images-p frame)
       (or (image-type-available-p 'png)
           (image-type-available-p 'webp)
           (image-type-available-p 'jpeg)
           (image-type-available-p 'gif)
           (image-type-available-p 'imagemagick))))

(defun appkit-media-image-capable-frame (&optional buffer)
  "Return an image-capable frame suitable for rendering BUFFER.

Prefer BUFFER's canonical graphical display window, then another live
image-capable frame.  Return nil when no such frame exists."
  (let ((target (or buffer (current-buffer))))
    (appkit-geometry--measure (cons 'image-capable-frame target)
      (or (appkit-geometry-display-frame
           target #'appkit-media-inline-image-rendering-available-p)
          (seq-find #'appkit-media-inline-image-rendering-available-p
                    (frame-list))))))

(defun appkit-media-image-object-valid-p (image)
  "Return non-nil when IMAGE can be rendered by Emacs."
  (and image
       (condition-case nil
           (progn
             (image-size image t)
             t)
         (error nil))))

(defconst appkit-media-image-formats
  '((webp "image/webp" "webp")
    (png "image/png" "png" "apng")
    (jpeg "image/jpeg" "jpg" "jpeg")
    (gif "image/gif" "gif")
    (bmp "image/bmp" "bmp")
    (heic "image/heic" "heic" "heif")
    (avif "image/avif" "avif")
    (tiff "image/tiff" "tif" "tiff")
    (svg "image/svg+xml" "svg" "svgz")
    (lottie "application/lottie+json" "lottie"))
  "Image types, MIME types, and ordered filename extensions.")

(defun appkit-media-image-type-mime (type)
  "Return the MIME type for image TYPE, or nil."
  (cadr (assq type appkit-media-image-formats)))

(defun appkit-media-image-decoder (type)
  "Return an available Emacs decoder for the detected image TYPE."
  (when type
    (cond ((image-type-available-p type) type)
          ((and (assq type appkit-media-image-formats)
                (image-type-available-p 'imagemagick)
                (memq (intern (upcase (symbol-name type))) (imagemagick-filter-types)))
           'imagemagick))))

(defvar appkit-media--file-presentations (make-hash-table :test #'equal :weakness 'value)
  "Reclaimable file metadata and prepared displays keyed by content version.")

(defvar appkit-media--previous-file-presentations (make-hash-table :test #'equal :weakness 'value)
  "Previous generation of reclaimable file presentations.")

(defun appkit-media-file-version (file)
  "Identify the current contents of local regular FILE, following symlinks.
Return (ABSOLUTE-FILE MTIME CTIME SIZE INODE DEVICE), or nil."
  (when (and (stringp file) (not (file-remote-p file)))
    (let* ((local (expand-file-name file))
           (attrs (file-attributes local)))
      (when (stringp (file-attribute-type attrs))
        (setq attrs (file-attributes (file-truename local))))
      (when (and attrs (eq (aref (file-attribute-modes attrs) 0) ?-))
        (list local (file-attribute-modification-time attrs)
              (file-attribute-status-change-time attrs) (file-attribute-size attrs)
              (file-attribute-inode-number attrs) (file-attribute-device-number attrs))))))

(defun appkit-media-cached-file-presentation (file geometry prepare &optional cache)
  "Return the immutable result of PREPARE for local FILE at GEOMETRY.
FILE can also be a version already obtained with `appkit-media-file-version'.
GEOMETRY identifies the operation and all its display inputs.  PREPARE takes
no arguments.  A replaced or modified file starts a new cache entry.  Values
are weakly held by default.  Pass an owner-scoped hash table in CACHE to
release entries at teardown.  Nil results and missing files are never cached."
  (if-let* ((version (if (consp file) file (appkit-media-file-version file)))
            (key (cons geometry version)))
      (if cache
          (or (gethash key cache)
              (when-let* ((value (funcall prepare))) (puthash key value cache)))
        (or (gethash key appkit-media--file-presentations)
            (when-let* ((value (or (gethash key appkit-media--previous-file-presentations)
                                   (funcall prepare))))
              (remhash key appkit-media--previous-file-presentations)
              (when (>= (hash-table-count appkit-media--file-presentations) 512)
                (setq appkit-media--previous-file-presentations appkit-media--file-presentations
                      appkit-media--file-presentations (make-hash-table :test #'equal :weakness 'value)))
              (puthash key value appkit-media--file-presentations))))
    (funcall prepare)))

(defun appkit-media--image-header (file version)
  "Read FILE's type, container and intrinsic raster geometry."
  (when version
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file nil 0 4096)
      (let* ((bytes (buffer-string))
             (raster (video-source-raster-type bytes))
             (type (or raster (image-type-from-buffer)
                       (cond ((and (string-prefix-p "BM" bytes) (>= (length bytes) 26)) 'bmp)
                             ((and (>= (length bytes) 12)
                                   (member (substring bytes 4 12) '("ftypavif" "ftypavis")))
                              'avif)
                             ((and (string-prefix-p "\037\213" bytes)
                                   (equal "svgz" (downcase (or (file-name-extension file) ""))))
                              'svg))))
             (size (video-source-raster-size file bytes raster))
             (apng (and (eq raster 'png) (video-source-apng-metadata file bytes)))
             (native (cond (apng 'apng)
                           ((or (null raster) (eq raster 'webp))
                            (video-source-format file nil bytes))))
             (format (or native type))
             (mime (if (eq format 'lottie)
                       (if (or (string-prefix-p "PK\003\004" bytes)
                               (equal (downcase (or (file-name-extension file) "")) "lottie"))
                           "application/zip+dotlottie" "application/lottie+json")
                     (appkit-media-image-type-mime type))))
        (list :version version :format format :type type :mime mime
              :width (car size) :height (cdr size)
              :animation-format (cond ((eq raster 'gif) 'gif)
                                      ((memq native '(webp lottie)) native))
              :animated-p (> (or (plist-get apng :frames) 0) 1))))))

(defun appkit-media-image-probe (file &optional header-only)
  "Return cached local FILE metadata without decoding raster pixels.
The plist has :format, :type (image header type), :mime, :width, :height and
:animated-p.  With HEADER-ONLY, skip GIF/WebP frame counts and the native
Lottie metadata query.  Unknown dimensions and unavailable files return nil
for the corresponding fields."
  (let* ((version (appkit-media-file-version file))
         (header (and version
                      (appkit-media-cached-file-presentation
                       version 'header
                       (lambda () (condition-case nil (appkit-media--image-header file version)
                                    (file-error nil)))))))
    (if (or header-only (not (plist-get header :animation-format)))
        header
      (appkit-media-cached-file-presentation
       version 'frames
       (lambda ()
         (let ((metadata (pcase (plist-get header :animation-format)
                           ('gif (video-source-gif-metadata file))
                           ('webp (video-source-webp-metadata file))
                           ('lottie (video-source-lottie-metadata file)))))
           (let ((result (copy-sequence header)))
             (setf (plist-get result :animated-p) (> (or (plist-get metadata :frames) 0) 1))
             (dolist (dimension '(:width :height))
               (when (plist-get metadata dimension)
                 (setf (plist-get result dimension) (plist-get metadata dimension))))
             result)))))))

(defun appkit-media-image-file-size (file)
  "Return intrinsic (WIDTH . HEIGHT) for FILE without decoding raster pixels."
  (let* ((header (appkit-media-image-probe file t))
         (probe (if (eq (plist-get header :format) 'lottie)
                    (appkit-media-image-probe file) header)))
    (when-let* ((width (plist-get probe :width)) (height (plist-get probe :height)))
      (cons width height))))

(defun appkit-media-image-mime-type (file)
  "Return the SVG-embeddable MIME type signed by FILE's contents."
  (let ((header (appkit-media-image-probe file t)))
    (and (memq (plist-get header :type) '(png jpeg webp gif svg))
         (plist-get header :mime))))

(cl-defun appkit-media-circular-image-from-file (file diameter &key width height top cache)
  "Return FILE cropped to a circle of DIAMETER pixels on a transparent canvas.
WIDTH and HEIGHT default to DIAMETER.  Center the circle horizontally and
vertically unless TOP supplies a vertical pixel offset.  CACHE is owner-scoped."
  (when-let* (((numberp diameter)) ((> diameter 0))
              ((image-type-available-p 'svg)) ((fboundp 'svg-embed-base-uri-image))
              (version (appkit-media-file-version file))
              (size (max 1 (round diameter)))
              (width (max 1 (round (or width size))))
              (height (max 1 (round (or height size))))
              (bounds (list (/ (- width size) 2.0) (or top (/ (- height size) 2.0)) size size)))
    (appkit-media-cached-file-presentation
     version (list 'circle width height bounds)
     (lambda ()
       (when (appkit-media-image-mime-type file)
         (appkit-media-raster-poster file width height 'cover 'circle bounds
                                      :width width :height height :appkit-media-file-version version)))
     cache)))

(defun appkit-media-cropped-preview-image-from-file
    (file pixel-width pixel-height &optional insets &rest options)
  "Return FILE center-cropped to a PIXEL-WIDTH by PIXEL-HEIGHT preview.
INSETS optionally reserves transparent (TOP RIGHT BOTTOM LEFT) gutters.
OPTIONS are per-occurrence keywords for `appkit-media-image-with-resource'."
  (when-let* (((numberp pixel-width)) ((> pixel-width 0))
              ((numberp pixel-height)) ((> pixel-height 0))
              ((image-type-available-p 'svg)) ((fboundp 'svg-embed-base-uri-image))
              (version (appkit-media-file-version file))
              (width (max 1 (round pixel-width))) (height (max 1 (round pixel-height)))
              (poster
               (appkit-media-cached-file-presentation
                version (list 'crop width height (copy-sequence insets))
                (lambda ()
                  (when (appkit-media-image-mime-type file)
                    (pcase-let* ((`(,top ,right ,bottom ,left)
                                  (mapcar (lambda (n) (max 0 (round (or n 0))))
                                          (take 4 (append insets '(0 0 0 0)))))
                                 (x (min (1- width) left)) (y (min (1- height) top))
                                 (bounds (list x y (max 1 (- width x right))
                                               (max 1 (- height y bottom)))))
                      (appkit-media-raster-poster file width height 'cover 'rect bounds
                                                   :height height :appkit-media-file-version version))))))
              (image (cons 'image (plist-put (copy-sequence (cdr poster)) :appkit-media-nslices
                                             (max 1 (ceiling height (appkit-geometry-base-line-pixel-height)))))))
    (if options
        (appkit-media--prepare-file-image image file (append options '(:fit cover))
                                          (appkit-media-image-probe file))
      image)))

(defun appkit-media-append-video-play-icon
    (svg width height &optional origin-x origin-y)
  "Append a centered play icon to SVG within WIDTH and HEIGHT.

ORIGIN-X and ORIGIN-Y position the box within a larger SVG."
  (when (and (fboundp 'svg-circle) (fboundp 'svg-polygon))
    (let* ((x (or origin-x 0))
           (y (or origin-y 0))
           (center-x (+ x (/ width 2.0)))
           (center-y (+ y (/ height 2.0)))
           (radius (/ height
                      (max 0.1
                           (float
                            appkit-media-video-play-icon-radius-divisor))))
           (offset (/ radius 8.0))
           (left (+ x offset (/ (- width radius) 2.0)))
           (right (+ x offset (/ (+ width radius) 2.0)))
           (top (+ y (/ (- height radius) 2.0)))
           (bottom (+ y (/ (+ height radius) 2.0))))
      (svg-circle
       svg center-x center-y radius
       :fill "#000000"
       :fill-opacity appkit-media-video-play-icon-circle-opacity)
      (svg-polygon
       svg
       (list (cons left top) (cons left bottom) (cons right center-y))
       :fill "#ffffff"
       :fill-opacity appkit-media-video-play-icon-triangle-opacity))))

(defun appkit-media--horizontal-strip-item-ratio (item)
  "Return ITEM's positive aspect ratio, or 1.0."
  (let* ((file (plist-get item :file))
         (declared-width (plist-get item :width))
         (declared-height (plist-get item :height))
         (file-size
          (and (not (and (numberp declared-width)
                         (numberp declared-height)))
               file
               (appkit-media-image-file-size file)))
         (width (or declared-width (car-safe file-size)))
         (height (or declared-height (cdr-safe file-size))))
    (if (and (numberp width) (> width 0)
             (numberp height) (> height 0))
        (/ (float width) height)
      1.0)))

(defun appkit-media-horizontal-strip-plan
    (items pixel-height pixel-gap &optional pixel-offset)
  "Return backend-neutral horizontal scene geometry for ITEMS.

Each item is a plist accepted by `appkit-media-horizontal-strip-image'.
PIXEL-HEIGHT fixes the scene height, PIXEL-GAP separates items, and optional
PIXEL-OFFSET identifies the scene x coordinate at the viewport's left edge.
The returned plist contains `:width', `:height', `:gap', `:offset', and
`:items'.  Each planned item retains its source plist and has integer `:x',
`:width', and `:id' values."
  (when (and items
             (numberp pixel-height)
             (> pixel-height 0)
             (numberp pixel-gap)
             (>= pixel-gap 0)
             (or (null pixel-offset) (numberp pixel-offset)))
    (let* ((height (max 1 (round pixel-height)))
           (gap (max 0 (round pixel-gap)))
           (geometry
            (cl-loop for item in items
                     for index from 0
                     for display-width = (plist-get item :display-width)
                     for width = (max
                                  1
                                  (round
                                   (if (and (numberp display-width)
                                            (> display-width 0))
                                       display-width
                                     (* height
                                        (appkit-media--horizontal-strip-item-ratio
                                         item)))))
                     collect
                     (list :item item
                           :id (or (plist-get item :id) index)
                           :width width)))
           (strip-width
            (+ (apply #'+ (mapcar (lambda (cell)
                                    (plist-get cell :width))
                                  geometry))
               (* gap (1- (length geometry)))))
           (offset
            (min (max 0 (round (or pixel-offset 0)))
                 (max 0 (1- strip-width))))
           (x 0))
      (dolist (cell geometry)
        (plist-put cell :x x)
        (setq x (+ x (plist-get cell :width) gap)))
      (list :width strip-width
            :height height
            :gap gap
            :offset offset
            :items geometry))))

(defvar-local appkit-media--horizontal-strip-images nil
  "Weak scene cache; the buffer's live media tracks own the descriptors.")

(defun appkit-media-horizontal-strip-image
    (items pixel-height pixel-gap &optional pixel-offset)
  "Return ITEMS rendered at PIXEL-HEIGHT with PIXEL-GAP scene spacing.

Each item may contain `:file', `:width', `:height', `:id', `:display-width',
`:fit', and `:play-icon'.  Optional PIXEL-OFFSET moves that scene x coordinate
to the left edge without changing the display width.  Item IDs become image
map hot spots in visible coordinates.  Return nil when SVG is unavailable.

Reuse live descriptors for unchanged scenes in the current buffer.  File
replacement, geometry and presentation settings participate in cache identity.
Do not mutate the returned descriptor.  Rasterization is deferred to display."
  (when-let* ((plan (appkit-media-horizontal-strip-plan items pixel-height pixel-gap))
              (image (appkit-media--strip-image-from-plan plan)))
    (appkit-media--strip-view image plan (or pixel-offset 0))))

(defun appkit-media--strip-view (image plan offset)
  "Move the viewport of the immutable zero-offset IMAGE for PLAN to OFFSET."
  (when (numberp offset)
    (let* ((width (plist-get plan :width))
           (height (plist-get plan :height))
           (offset (min (max 0 (round offset)) (1- width))))
      (if (zerop offset) image
        (let* ((props (copy-sequence (cdr image)))
               (data (plist-get props :data))
               (image-map
                (cl-loop for cell in (plist-get plan :items)
                         for x = (- (plist-get cell :x) offset)
                         for left = (max 0 x)
                         for right = (min width (+ x (plist-get cell :width)))
                         when (< left right)
                         collect (list `(rect . ((,left . 0) . (,right . ,height)))
                                       (plist-get cell :id)
                                       '(:pointer hand :help-echo "Open media")))))
          (save-match-data
            (when (string-match "viewBox=\"0 0 " data)
              (setf (plist-get props :data)
                    (replace-match (format "viewBox=\"%d 0 " offset) t t data)
                    (plist-get props :map) image-map
                    (plist-get props :original-map) (copy-tree image-map t)
                    (plist-get props :appkit-media-strip-offset) offset)
              (cons 'image props))))))))

(defun appkit-media--svg-base-uri (path)
  "Return an SVG base filename alongside canonical local PATH."
  (expand-file-name ".appkit-poster.svg" (file-name-directory path)))

(defun appkit-media--strip-directory (paths)
  "Return the closest directory containing all canonical PATHS, when one exists."
  (when-let* ((files (delq nil (copy-sequence paths)))
              (directory (file-name-directory (car files))))
    (dolist (path (cdr files))
      (while (and directory (not (string-prefix-p directory path)))
        (setq directory (file-name-parent-directory directory))))
    directory))

(defun appkit-media--strip-image-from-plan (plan)
  "Prepare the zero-offset SVG and complete hotspot map for PLAN."
  (when (and (image-type-available-p 'svg) (fboundp 'svg-image))
    (condition-case nil
        (let* ((height (plist-get plan :height))
               (width (plist-get plan :width))
               (geometry (plist-get plan :items))
               (items (mapcar (lambda (cell) (plist-get cell :item)) geometry))
               (nslices (max 1 (ceiling height (appkit-geometry-base-line-pixel-height))))
               (versions (mapcar (lambda (item)
                                   (appkit-media-file-version (plist-get item :file)))
                                 items))
               (key (list plan nslices image-transform-smoothing
                          (and (cl-some (lambda (item) (plist-get item :play-icon)) items)
                               (list appkit-media-video-play-icon-radius-divisor
                                     appkit-media-video-play-icon-circle-opacity
                                     appkit-media-video-play-icon-triangle-opacity))
                          versions))
               (cache (or appkit-media--horizontal-strip-images
                          (setq appkit-media--horizontal-strip-images
                                (make-hash-table :test #'equal :weakness 'value)))))
          (or (gethash key cache)
              (let* ((svg (svg-create width height :viewBox (format "0 0 %d %d" width height)))
                     (paths (mapcar (lambda (item)
                                      (let ((file (plist-get item :file)))
                                        (and (appkit-media-image-mime-type file) (file-truename file))))
                                    items))
                     (directory (appkit-media--strip-directory paths))
                     image-map)
                (cl-loop for cell in geometry for path in paths do
                  (let* ((item (plist-get cell :item))
                         (x (plist-get cell :x))
                         (w (plist-get cell :width)))
                    (when path
                      (let ((attrs (list :x x :y 0 :width w :height height
                                         :preserveAspectRatio (if (eq (plist-get item :fit) 'cover)
                                                                  "xMidYMid slice" "xMidYMid meet"))))
                        (if directory
                            (apply #'svg-embed-base-uri-image svg
                                   (mapconcat #'url-hexify-string
                                              (split-string (substring path (length directory)) "/") "/")
                                   attrs)
                          ;; Separate filesystem volumes have no common base URI.
                          (apply #'svg-embed svg path (appkit-media-image-mime-type path) nil attrs)))
                      (when (plist-get item :play-icon)
                        (appkit-media-append-video-play-icon svg w height x 0)))
                    (push (list `(rect . ((,x . 0) . (,(+ x w) . ,height)))
                                (plist-get cell :id) '(:pointer hand :help-echo "Open media"))
                          image-map)))
                (setq image-map (nreverse image-map))
                (when-let* ((image
                             (apply #'svg-image svg :ascent 'center :height height :scale 1.0
                                    :map image-map :original-map (copy-tree image-map t)
                                    :appkit-media-nslices nslices
                                    :appkit-media-strip-widths
                                    (mapcar (lambda (cell) (plist-get cell :width)) geometry)
                                    :appkit-media-strip-offset 0
                                    :appkit-media-file-version versions
                                    (and directory (list :base-uri (expand-file-name ".appkit-poster.svg" directory))))))
                  (puthash (copy-tree key) image cache)))))
      (error nil))))

(cl-defstruct (appkit-media--thumbnail
               (:constructor appkit-media--thumbnail-create)
               (:copier nil))
  "Immutable thumbnail source and authored pixel geometry, never a player."
  (source nil :read-only t)
  (width nil :read-only t)
  (height nil :read-only t)
  (fit nil :read-only t)
  (background nil :read-only t)
  (animated-p nil :read-only t)
  (poster nil :read-only t))

(cl-defstruct (appkit-media--thumbnail-job
               (:constructor appkit-media--thumbnail-job-create))
  thumbnail
  buffer
  player
  session
  inline
  timer
  finished)

(defvar appkit-media--thumbnail-cache
  (make-hash-table :test #'equal :weakness 'key-or-value)
  "Posters retained by their plans or by visible image specs holding the key.")

(defvar appkit-media--thumbnail-waiting nil)
(defvar appkit-media--thumbnail-tail nil)
(defvar appkit-media--thumbnail-active nil)
(defvar appkit-media--thumbnail-timer nil)

(cl-defstruct (appkit-media--poster-frame (:constructor appkit-media--poster-frame-create))
  canvas copies)

(defvar appkit-media--poster-frames (make-hash-table :test #'eq :weakness 'key)
  "One-shot frames shared by their independently sized native Canvas copies.")

(defun appkit-media--copy-canvas (image)
  "Copy IMAGE's pixels and geometry, including a first frame still in flight."
  (let ((copy (video-canvas-copy image)))
    (when-let* ((frame (gethash image appkit-media--poster-frames)))
      (puthash copy frame appkit-media--poster-frames)
      (when-let* ((copies (appkit-media--poster-frame-copies frame)))
        (puthash copy t copies)))
    copy))

(defun appkit-media--publish-poster (canvas)
  "Publish CANVAS's finished first frame to any surviving occurrence copies."
  (when-let* ((frame (gethash canvas appkit-media--poster-frames))
              (copies (appkit-media--poster-frame-copies frame)))
    (setf (appkit-media--poster-frame-copies frame) nil)
    (maphash (lambda (copy _)
               (video-native-canvas-copy (appkit-media--poster-frame-canvas frame) copy)
               (canvas-refresh copy))
             copies)))

(defun appkit-media--thumbnail-schedule ()
  "Coalesce asynchronous poster work outside rendering and redisplay."
  (unless (timerp appkit-media--thumbnail-timer)
    (setq appkit-media--thumbnail-timer
          (run-at-time 0 nil #'appkit-media--thumbnail-pump))))

(defun appkit-media--thumbnail-finish (job &optional error)
  "Release JOB's first-frame decoder exactly once, reporting ERROR."
  (unless (appkit-media--thumbnail-job-finished job)
    (setf (appkit-media--thumbnail-job-finished job) t)
    (when-let* ((timer (appkit-media--thumbnail-job-timer job)))
      (cancel-timer timer))
    (unwind-protect
        (progn
          (unwind-protect
              (when-let* ((session (appkit-media--thumbnail-job-session job)))
                (video-session-close session))
            (when-let* ((buffer (appkit-media--thumbnail-job-buffer job))
                        ((buffer-live-p buffer)))
              (kill-buffer buffer)))
          (when error
            ;; A failed source must not remain an invisible loading surface.
            (let* ((thumbnail (appkit-media--thumbnail-job-thumbnail job))
                   (canvas (appkit-media--thumbnail-poster thumbnail))
                   (width (appkit-media--thumbnail-width thumbnail))
                   (height (appkit-media--thumbnail-height thumbnail)))
              (video-native-canvas-fill canvas width height 0 0 width height #x993333)
              (canvas-refresh canvas))
            (message "Thumbnail unavailable: %s" error))
          (appkit-media--publish-poster
           (appkit-media--thumbnail-poster (appkit-media--thumbnail-job-thumbnail job))))
      (setq appkit-media--thumbnail-active (delq job appkit-media--thumbnail-active))
      (when appkit-media--thumbnail-waiting (appkit-media--thumbnail-schedule)))))

(defun appkit-media--thumbnail-error (player error)
  "Retire a one-shot thumbnail PLAYER on native ERROR."
  (when-let* ((job (cl-find player appkit-media--thumbnail-active
                            :key #'appkit-media--thumbnail-job-player :test #'eq)))
    (appkit-media--thumbnail-finish job error)))

(defun appkit-media--thumbnail-pump ()
  "Run at most two one-shot native decoders, without waiting for a frame."
  (setq appkit-media--thumbnail-timer nil)
  (while (and appkit-media--thumbnail-waiting
              (< (length appkit-media--thumbnail-active) 2))
    (let* ((job (pop appkit-media--thumbnail-waiting))
           (thumbnail (appkit-media--thumbnail-job-thumbnail job))
           (buffer (generate-new-buffer " *appkit-thumbnail*")))
      (unless appkit-media--thumbnail-waiting (setq appkit-media--thumbnail-tail nil))
      (push job appkit-media--thumbnail-active)
      (setf (appkit-media--thumbnail-job-buffer job) buffer)
      (condition-case err
          (with-current-buffer buffer
            (setq-local face-remapping-alist
                        `((default (:background ,(appkit-media--thumbnail-background thumbnail)))))
            (let* ((width (appkit-media--thumbnail-width thumbnail))
                   (height (appkit-media--thumbnail-height thumbnail))
                   (session (video-session-create
                             (appkit-media--thumbnail-source thumbnail)
                             :kind 'image
                             :muted t)))
              (setf (appkit-media--thumbnail-job-session job) session
                    (appkit-media--thumbnail-job-player job) (video-session-player session)
                    (appkit-media--thumbnail-job-timer job)
                    (run-at-time 15 nil #'appkit-media--thumbnail-finish
                                 job "First frame timed out"))
              (let ((inline
                      (video-session-inline-create
                       session width height
                       :fit (appkit-media--thumbnail-fit thumbnail)
                       :corner-radius (if (plist-get (cdr (appkit-media--thumbnail-poster thumbnail))
                                                     :video-static-poster)
                                          0
                                        (/ (min width height) 5.0))
                       :canvas (appkit-media--thumbnail-poster thumbnail)
                       :controls-p nil
                       :visible-function (lambda (_) t)
                       :alive-function (lambda (_) (not (appkit-media--thumbnail-job-finished job)))
                       :activate-function
                       (lambda (_inline _canvas)
                         ;; Close after dispatch unwinds, not during target traversal.
                         (unless (appkit-media--thumbnail-job-finished job)
                           (when-let* ((timer (appkit-media--thumbnail-job-timer job)))
                             (cancel-timer timer))
                           (setf (appkit-media--thumbnail-job-timer job)
                                 (run-at-time 0 nil #'appkit-media--thumbnail-finish job)))))))
                (setf (appkit-media--thumbnail-job-inline job) inline)
                (video-inline-prepare inline))))
        (error (appkit-media--thumbnail-finish job (error-message-string err)))))))

(defun appkit-media--draw-raster-poster (svg name width height fit shape bounds)
  "Draw the relative image NAME into SVG, optionally clipped within BOUNDS."
  (pcase-let ((`(,x ,y ,w ,h) (or bounds (list 0 0 width height))))
    (when shape
      (let ((clip (svg-clip-path svg :id "thumb")))
        (pcase shape
          ('circle (let ((r (/ w 2.0))) (svg-circle clip (+ x r) (+ y r) r)))
          ('rounded (let ((r (/ (min w h) 5.0))) (svg-rectangle clip x y w h :rx r :ry r)))
          ('rect (svg-rectangle clip x y w h)))))
    (apply #'svg-embed-base-uri-image svg name :x x :y y :width w :height h
           :preserveAspectRatio (pcase fit
                                  ('cover "xMidYMid slice")
                                  ('contain-start "xMinYMin meet")
                                  (_ "xMidYMid meet"))
           (and shape '(:clip-path "url(#thumb)")))))

(defun appkit-media-raster-poster (file width height fit &optional shape bounds &rest properties)
  "Draw local image FILE in a WIDTH by HEIGHT SVG.
FIT is `cover', `contain' or `contain-start' (aligned top left).
SHAPE optionally clips to `circle', `rounded' or `rect' within BOUNDS
(X Y W H).  PROPERTIES are passed to `svg-image'."
  (let* ((path (file-truename file))
         (layout (list (url-hexify-string (file-name-nondirectory path)) width height fit shape bounds))
         (svg (svg-create width height)))
    (apply #'appkit-media--draw-raster-poster svg layout)
    (apply #'svg-image svg :base-uri (appkit-media--svg-base-uri path)
           :ascent 'center :scale 1.0 :appkit-media-intrinsic-size (cons width height)
           :appkit-media-poster-layout layout properties)))

(defun appkit-media--queue-first-frame (thumbnail)
  "Queue one asynchronous draw into THUMBNAIL's poster."
  (let ((cell (list (appkit-media--thumbnail-job-create :thumbnail thumbnail))))
    (if appkit-media--thumbnail-waiting
        (setcdr appkit-media--thumbnail-tail cell)
      (setq appkit-media--thumbnail-waiting cell))
    (setq appkit-media--thumbnail-tail cell))
  (add-hook 'video-player-error-hook #'appkit-media--thumbnail-error)
  (appkit-media--thumbnail-schedule))

(defun appkit-media--thumbnail-get (file width height fit &optional background probe)
  "Return FILE's shared poster plan for WIDTH, HEIGHT and FIT.
BACKGROUND applies to opaque Canvas posters.  PROBE is FILE's image metadata."
  (let* ((probe (or probe (appkit-media-image-probe file)))
         (animated (plist-get probe :animated-p))
         (static (and (not animated) (memq (plist-get probe :type) '(png jpeg gif webp))
                      (image-type-available-p 'svg) (fboundp 'svg-embed-base-uri-image)))
         (background (unless static
                       (require 'video-inline)
                       (or background (video-background-color))))
         (key (list (or (plist-get probe :version) file) width height fit background)))
    (or (gethash key appkit-media--thumbnail-cache)
        (when-let* ((poster (if static
                                (appkit-media-raster-poster file width height fit 'rounded nil
                                                            :appkit-media-file-version (plist-get probe :version))
                              (video-canvas-create width height "#999999"))))
          (let ((thumbnail (appkit-media--thumbnail-create
                            :source file :width width :height height :animated-p animated
                            :fit fit :poster poster :background background)))
            (setf (plist-get (cdr poster) :width) (cons (/ (float width) height) 'ch)
                  (plist-get (cdr poster) :height) '(1 . ch))
            (unless static
              (appkit-media--queue-first-frame thumbnail))
            (puthash key thumbnail appkit-media--thumbnail-cache))))))

(cl-defstruct (appkit-media--image-binding
               (:constructor appkit-media--image-binding-create)
               (:copier nil))
  "Per-use behavior of a prepared image, independent of its pixel cache key."
  (playback nil :read-only t)
  (slot-key nil :read-only t)
  (track nil :read-only t))

(defvar appkit-media--image-bindings (make-hash-table :test #'eq :weakness 'key)
  "Bindings owned by prepared descriptors, independent of image equality.
A new view of the same pixels inherits behavior only through AppKit's sizing
and decoration functions.  An ordinary Lisp copy is a static poster.")

(defun appkit-media--image-binding (image)
  "Return the binding for IMAGE, including older annotated descriptors."
  (or (gethash image appkit-media--image-bindings)
      (let ((props (cdr-safe image)))
        (when (or (plist-get props :appkit-media-playback)
                  (plist-get props :appkit-media-slot-key)
                  (plist-get props :appkit-media-track))
          (appkit-media--image-binding-create
           :playback (plist-get props :appkit-media-playback)
           :slot-key (plist-get props :appkit-media-slot-key)
           :track (plist-get props :appkit-media-track))))))

(defun appkit-media-image-playback (image)
  "Return the playback plan of prepared IMAGE."
  (when-let* ((binding (appkit-media--image-binding image)))
    (appkit-media--image-binding-playback binding)))

(defun appkit-media-image-slot-key (image)
  "Return the stable presentation slot of prepared IMAGE."
  (when-let* ((binding (appkit-media--image-binding image)))
    (appkit-media--image-binding-slot-key binding)))

(defun appkit-media--bind-image (image binding)
  "Attach BINDING to the fresh descriptor IMAGE and return IMAGE."
  (when (and image binding)
    ;; A copy of a descriptor made before bindings were introduced can still
    ;; carry its old plan.  Never pass those fields to the native image cache.
    (let ((props (cdr image)))
      (dolist (key '(:appkit-media-playback :appkit-media-slot-key :appkit-media-track))
        (cl-remf props key))
      (setcdr image props))
    (puthash image binding appkit-media--image-bindings))
  image)

(defun appkit-media--image-poster (image)
  "Return IMAGE's shared first-frame pixel store, or IMAGE itself."
  (if-let* ((thumbnail (plist-get (cdr image) :appkit-media-thumbnail)))
      (appkit-media--thumbnail-poster thumbnail)
    image))

(cl-defstruct (appkit-media--occurrence
               (:constructor appkit-media--occurrence-create)
               (:copier nil))
  "Immutable image occurrence and its authored span geometry."
  (image nil :read-only t)
  (span-length nil :read-only t)
  (slices nil :read-only t)
  (prepared-binding nil :read-only t))

(defun appkit-media--occurrence-binding (occurrence)
  "Read the behavior captured for OCCURRENCE, including spans predating bindings."
  (condition-case nil
      (appkit-media--occurrence-prepared-binding occurrence)
    (args-out-of-range
     (appkit-media--image-binding (appkit-media--occurrence-image occurrence)))))

(defun appkit-media--image-occurrence (image span-length slices)
  "Capture IMAGE's binding for an independent SPAN-LENGTH by SLICES occurrence."
  (let* ((thumbnail (plist-get (cdr image) :appkit-media-thumbnail))
         (binding (appkit-media--image-binding image))
         (plan (and binding (appkit-media--image-binding-playback binding))))
    (when (or (and binding (appkit-media--image-binding-track binding))
              (if thumbnail
                  (or (appkit-media--thumbnail-background thumbnail)
                      (and plan
                           (or (appkit-media-playback-interaction plan)
                               (and (appkit-media-playback-autoplay plan)
                                    (appkit-media-playback-animated-p plan))
                               (appkit-media-playback-inline-autoplay plan))))
                plan))
      (appkit-media--occurrence-create :image image :prepared-binding binding
                                       :span-length span-length :slices slices))))

(defun appkit-media--file-animated-p (file)
  "Return non-nil when local FILE contains multiple native animation frames."
  (plist-get (appkit-media-image-probe file) :animated-p))

(defun appkit-media-animated-image-p (image)
  "Return non-nil when IMAGE has known animation capability."
  (when (eq (car-safe image) 'image)
    (when-let* ((playback (appkit-media-image-playback image)))
      (appkit-media-playback-animated-p playback))))

(cl-defun appkit-media-image-with-resource
    (image resource &key (kind 'image) label (interaction 'media)
     (autoplay t) muted inline-autoplay loop (animated 'auto)
     source-probe preview-size resolve-function cache-key cache-directory cache-policy live
     request-headers animation-loop-policy (fit 'contain)
     (slot-key (bound-and-true-p appkit-projection-printing-key)))
  "Return a poster copy of IMAGE prepared to display RESOURCE.
Ordinary image descriptors are shallow-copied.  Native Canvas images are
explicitly snapshotted with their pixels into a static poster; a Lisp-only
copy would lose the backing store.  IMAGE, including a live Canvas, is not
reconfigured.  PREVIEW-SIZE sets the fitted (WIDTH . HEIGHT) in default-scale
pixels and its row count on the returned descriptor.

Playback metadata replaces any previous plan, including a previous resource.
Use `appkit-media-image-playback' to read the plan.  AppKit display sizing
preserves it, while an ordinary Lisp copy carries only the pixel descriptor.
ANIMATED defaults to local source metadata, or IMAGE's known capability when
RESOURCE has no local file.  Its `auto', t or nil directive is retained for
later resolution.  SOURCE-PROBE is the result of `appkit-media-image-probe'
for the local file.  Preparing a descriptor starts no playback or acquisition.
INTERACTION nil preserves enclosing actions; `media' supplies normal media
actions and `open' always opens the viewer.  AUTOPLAY is eligibility for
image animation, not a request to start playback.  MUTED, INLINE-AUTOPLAY,
and LOOP are explicit video policy; INLINE-AUTOPLAY is opt-in so ordinary
video does not start itself.  CACHE-POLICY, LIVE, and REQUEST-HEADERS are
retained in the plan for the eventual presentation.  RESOLVE-FUNCTION may
acquire RESOURCE on demand.
SLOT-KEY identifies this presentation slot within its Surface across reprints;
it must not include geometry.  The current projection row is the default.
Use distinct keys for repeated media in a row, or nil to disable retention.
CACHE-KEY identifies content independently of expiring source URLs."
  (when image
    (let* ((copy (if (eq (plist-get (cdr image) :type) 'canvas)
                     (appkit-media--copy-canvas image)
                   (cons 'image (copy-sequence (cdr image)))))
           (file (alist-get 'file resource))
           (thumbnail (plist-get (cdr image) :appkit-media-thumbnail))
           (animated-p
            (if (eq animated 'auto)
                (cond
                 (source-probe (plist-get source-probe :animated-p))
                 ((and thumbnail (equal file (appkit-media--thumbnail-source thumbnail)))
                  (appkit-media--thumbnail-animated-p thumbnail))
                 (file (appkit-media--file-animated-p file))
                 (t (appkit-media-animated-image-p image)))
              (and animated t))))
      (when preview-size
        (setf (plist-get (cdr copy) :appkit-media-preview-size) preview-size
              (plist-get (cdr copy) :appkit-media-nslices)
              (appkit-media--preview-size-rows preview-size)))
      (appkit-media--bind-image
       copy (appkit-media--image-binding-create
             :slot-key (copy-tree slot-key)
             :playback (appkit-media-playback-create
                        :resource resource :kind kind :label label
                        :interaction interaction :autoplay autoplay :muted muted
                        :inline-autoplay inline-autoplay :loop loop :animation animated
                        :animated-p (and animated-p t) :resolve-function resolve-function
                        :cache-key cache-key :cache-directory cache-directory
                        :cache-policy cache-policy :live live :request-headers request-headers
                        :animation-loop-policy animation-loop-policy :fit fit))))))

(defun appkit-media-image-display-string (image fallback)
  "Return FALLBACK displayed as IMAGE, or FALLBACK when IMAGE is nil.

Each occurrence has its own full-image display slice, so adjacent uses of a
cached image stay separate without copying its pixels.  Playback annotations
are inert until the containing text is mounted."
  (if (not image)
      fallback
    (let ((string
           (propertize (or fallback " ")
                        'display (list '(slice 0 0 1.0 1.0)
                                       (appkit-media--image-poster image))
                        'rear-nonsticky '(display appkit-media-occurrence))))
      (when-let* ((occurrence (appkit-media--image-occurrence image (length string) 1)))
        (put-text-property 0 (length string) 'appkit-media-occurrence occurrence string))
      string)))

(defun appkit-media-one-line-image-display-string (image fallback)
  "Return FALLBACK displayed as a current-line thumbnail for IMAGE.

IMAGE should come from `appkit-media-one-line-preview-image-from-file'.
Cached descriptors are copied and sized in character-relative units, so both
axes follow text zoom.  Numeric maximum widths are converted from their
default-scale pixel budget.  FALLBACK remains the underlying terminal text;
nil IMAGE returns it unchanged."
  (if (not image)
      fallback
    (let* ((render-image
            (appkit-media-image-with-height
             image (appkit-media-ch-height-spec 1)))
           (properties (cdr render-image))
           (max-width (plist-get properties :max-width))
           (thumbnail (plist-get properties :appkit-media-thumbnail)))
      (if thumbnail
          (setq properties
                (plist-put properties :width
                           (cons (/ (float (appkit-media--thumbnail-width thumbnail))
                                    (appkit-media--thumbnail-height thumbnail))
                                 'ch)))
        (cl-remf properties :width))
      (cl-remf properties :max-height)
      (when (numberp max-width)
        (setq properties
              (plist-put
               properties :max-width
               (cons (/ (float max-width)
                        (appkit-geometry-base-column-pixel-width))
                     'cw))))
      (setq properties (plist-put properties :scale 1.0))
      (setcdr render-image properties)
      (appkit-media-image-display-string render-image fallback))))

(defun appkit-media--display-image-spec (display)
  "Return an image spec nested in DISPLAY, including sliced displays."
  (cond
   ((and (consp display) (eq (car display) 'image)) display)
   ((and (consp display)
         (consp (car display))
         (eq (caar display) 'slice)
         (consp (cadr display))
         (eq (car (cadr display)) 'image))
    (cadr display))))

(defun appkit-media-image-slice-count (image)
  "Return the line count used to render IMAGE as vertical slices."
  (let ((explicit-slices
         (plist-get (cdr-safe image) :appkit-media-nslices)))
    (if (and (integerp explicit-slices) (> explicit-slices 0))
        explicit-slices
      (let* ((size (ignore-errors (image-size image nil (selected-frame))))
             (height (cdr-safe size)))
        (max 1 (if (numberp height) (round height) 1))))))

(defun appkit-media-insert-slice-newline ()
  "Insert a newline between image slices without an extra line gap."
  (let ((newline-start (point)))
    (insert "\n")
    (add-text-properties newline-start (point)
                         '(line-height t
                           rear-nonsticky (line-height)))))

(defun appkit-media-image-with-height (image height)
  "Return IMAGE displayed at pixel or character-relative HEIGHT.

Static Canvas posters copy their actual pixels before display sizing.
Live Canvas descriptors retain the identity of their externally updated
pixel buffers.  Other image descriptors are copied as before."
  (let ((render-image
         (cond
          ((not (eq (plist-get (cdr-safe image) :type) 'canvas))
           (cons 'image (copy-sequence (cdr-safe image))))
          ((plist-get (cdr image) :video-static-poster) (appkit-media--copy-canvas image))
          (t image))))
    (setf (plist-get (cdr render-image) :height) height)
    (unless (eq render-image image)
      (appkit-media--bind-image render-image (appkit-media--image-binding image)))
    render-image))

(defun appkit-media--line-slice-geometry (image &optional slices)
  "Return (RENDER-IMAGE SLICE-COUNT SLICE-HEIGHT) for displaying IMAGE.

RENDER-IMAGE is a copy sized to SLICE-COUNT current text lines.
SLICES, when provided, sets the line count for this occurrence."
  (let* ((slice-count (or slices (appkit-media-image-slice-count image)))
         (slice-height (appkit-geometry-default-line-pixel-height))
         (preview-size (plist-get (cdr image) :appkit-media-preview-size))
         (display-size (and preview-size
                            (appkit-media-preview-display-size
                             preview-size slice-height)))
         (render-image (appkit-media-image-with-height
                        image (or (cdr display-size)
                                  (* slice-count slice-height)))))
    (when display-size
      (setf (plist-get (cdr render-image) :max-width) (car display-size)))
    (when slices
      (setf (plist-get (cdr render-image) :appkit-media-nslices) slices))
    (list render-image slice-count slice-height)))

(defun appkit-media-image-slice-rows (image)
  "Return IMAGE as one current-line display string per slice.

This is the non-inserting counterpart of
`appkit-media-insert-image-slices'.  Each string is a single space
whose `display' is one row of a copy sized to N current text lines.
IMAGE is not mutated.  After `text-scale-mode', rebuild and call this
again so the rows follow the new line height."
  (pcase-let* ((`(,render-image ,slice-count ,slice-height)
                (appkit-media--line-slice-geometry image))
               (occurrence (appkit-media--image-occurrence render-image 1 slice-count)))
    (cl-loop for slice-index below slice-count
             collect
             (let ((row
                    (propertize
                     " "
                     'display (list (list 'slice
                                          0
                                          (* slice-index slice-height)
                                          1.0
                                          slice-height)
                                    (appkit-media--image-poster render-image))
                     'rear-nonsticky '(display appkit-media-occurrence))))
               (when occurrence
                 (put-text-property 0 1 'appkit-media-occurrence occurrence row))
               row))))

(defun appkit-media-insert-image-slices
    (image &optional action prefix-string fallback help-echo slices)
  "Insert IMAGE as vertical line slices with optional ACTION.

IMAGE should come from `appkit-media-preview-image-from-file'.  This
function does not mutate IMAGE.  It copies IMAGE, sizes the copy to N
times the current line, and inserts one slice per line.  After
`text-scale-mode', rebuild the buffer and call this again.

Insert PREFIX-STRING before every slice after the first.  FALLBACK is
the image's protocol alt text.  HELP-ECHO describes ACTION.
SLICES overrides the image's line count for this insertion."
  (let ((start (point)))
    (pcase-let*
        ((`(,render-image ,slice-count ,slice-height)
          (appkit-media--line-slice-geometry image slices))
         (label (or fallback "[image]"))
         (occurrence (appkit-media--image-occurrence render-image (length label) slice-count)))
      (dotimes (slice-index slice-count)
        (when (> slice-index 0)
          (appkit-media-insert-slice-newline)
          (when prefix-string
            (insert prefix-string)))
        (let ((slice-start (point))
              (slice (list 0
                           (* slice-index slice-height)
                           1.0
                           slice-height)))
          (insert-image (appkit-media--image-poster render-image) label nil slice)
          (when occurrence
            (add-text-properties
             slice-start (point)
             (list 'appkit-media-occurrence occurrence
                   'rear-nonsticky '(display appkit-media-occurrence))))
          (appkit-media-add-action-properties
           slice-start (point) action (or help-echo "Open media"))))
      (when occurrence
        (appkit-media-inline-mount start (point))))))


(defun appkit-media--pixels->chars-width (pixels)
  "Convert PIXELS to character columns using current frame metrics."
  (max 1
       (ceiling (/ (float (max 1 pixels))
                   (float (appkit-geometry-column-pixel-width))))))

(defun appkit-media-ch-height-spec (characters)
  "Return the `(HEIGHT . ch)' spec for CHARACTERS text lines."
  (cons (max 1 characters) 'ch))

(defun appkit-media-preview-fit-size (image-size max-width max-height)
  "Fit intrinsic IMAGE-SIZE within MAX-WIDTH and MAX-HEIGHT pixels.
Return a (WIDTH . HEIGHT) preview box at default text scale.  Reserve whole
rows while the aspect ratio fits.  A single row can hold a width-limited
panorama or a preview whose height budget is shorter than the line."
  (let* ((max-width (max 1 (floor max-width)))
         (max-height (max 1 (floor max-height)))
         (line-height (appkit-geometry-base-line-pixel-height))
         (width (max 1 (car image-size)))
         (height (max 1 (cdr image-size)))
         (rows (max 1 (min (round height line-height)
                           (floor max-height line-height)
                           (floor (* max-width height) (* width line-height)))))
         (fitted-height (min max-height (* rows line-height))))
    (cons (max 1 (min max-width (ceiling (* fitted-height width) height)))
          fitted-height)))

(defun appkit-media--preview-size-rows (size)
  "Return the number of default-scale rows occupied by fitted SIZE."
  (max 1 (floor (cdr size) (appkit-geometry-base-line-pixel-height))))

(defun appkit-media-preview-height-chars (image-size max-width max-height)
  "Return preview row count for IMAGE-SIZE within the default pixel budget."
  (appkit-media--preview-size-rows
   (appkit-media-preview-fit-size image-size max-width max-height)))

(defun appkit-media-preview-display-size (size &optional line-height)
  "Scale fitted default-scale preview SIZE to LINE-HEIGHT.
Use the current line height when LINE-HEIGHT is nil."
  (let ((base-height (appkit-geometry-base-line-pixel-height))
        (line-height (or line-height (appkit-geometry-default-line-pixel-height))))
    (cons (max 1 (round (* (car size) line-height) base-height))
          (max 1 (round (* (cdr size) line-height) base-height)))))

(cl-defun appkit-media-preview-placeholder-image (size &key label play-icon (bottom-gap 0))
  "Reserve fitted SIZE above BOTTOM-GAP pixels.
Center LABEL in the content, or below the transport badge when PLAY-ICON is set."
  (when (and (fboundp 'svg-create) (image-type-available-p 'svg)
             (appkit-media-image-capable-frame))
    (let* ((width (car size))
           (height (cdr size))
           (content-height (max 0 (- height bottom-gap)))
           (svg (svg-create width height))
           (color (or (face-foreground 'shadow nil t) "gray50")))
      (svg-rectangle svg 0 0 width content-height :fill color :fill-opacity 0.12)
      (when play-icon
        (appkit-media-append-video-play-icon svg width content-height))
      (when label
        (svg-text svg label :x (/ width 2)
                  :y (if play-icon (max 0 (- content-height 12)) (/ content-height 2))
                  :text-anchor "middle" :dominant-baseline "middle"
                  :font-size 13 :fill color))
      (svg-image svg :scale 1.0 :ascent 'center :appkit-media-preview-size size
                 :appkit-media-nslices (appkit-media--preview-size-rows size)))))

(cl-defun appkit-media-insert-image-preview
    (image &key source-size max-width max-height action prefix-string
           (fallback "[image]") help-echo)
  "Insert IMAGE or reserve its space while the preview loads.

Pass nil for IMAGE while loading and supply the intrinsic SOURCE-SIZE
as (WIDTH . HEIGHT) in positive pixels when known.  MAX-WIDTH and
MAX-HEIGHT bound that placeholder at default scale.  A ready IMAGE
carries its own layout.  The preview and FALLBACK share ACTION and HELP-ECHO.
PREFIX-STRING and FALLBACK are as in `appkit-media-insert-image-slices'."
  (let ((preview
          (or image
              (when source-size
                (appkit-media-preview-placeholder-image
                 (appkit-media-preview-fit-size
                  source-size (or max-width appkit-media-preview-max-width)
                  (or max-height appkit-media-preview-max-height)))))))
    (if preview
        (appkit-media-insert-image-slices
         preview action prefix-string fallback help-echo)
      (let ((start (point)))
        (insert fallback)
        (appkit-media-add-action-properties
         start (point) action (or help-echo "Open media"))))))

(cl-defun appkit-media-insert-preview-line
    (image &key loading source-size max-width max-height prefix action help-echo
           (fallback "[image]") (loading-label "[loading preview]")
           (unavailable-label "[preview unavailable]") (unavailable-face 'shadow))
  "Insert an attachment preview with the card's PREFIX and a trailing newline.
IMAGE supplies the ready preview and FALLBACK supplies its alt text.
When IMAGE is nil and LOADING is non-nil, reserve the declared SOURCE-SIZE
within MAX-WIDTH and MAX-HEIGHT and use LOADING-LABEL as its fallback.
Use UNAVAILABLE-LABEL and UNAVAILABLE-FACE for a missing or failed preview.
ACTION and HELP-ECHO apply to either the visual or its text."
  (let ((start (point)))
    (when (or image loading)
      (condition-case nil
          (appkit-media-insert-image-preview
           image :source-size source-size :max-width max-width :max-height max-height
           :action action :help-echo help-echo
           :fallback (if image fallback loading-label))
        (error
         (delete-region start (point))
         (setq image nil loading nil))))
    (unless (or image loading)
      (insert unavailable-label)
      (appkit-media-add-action-properties start (point) action (or help-echo "Open media")))
    (insert "\n")
    (appkit-ui-apply-line-prefix start (point) prefix)
    (unless image
      (appkit-ui-append-face start (point) (if loading 'shadow unavailable-face)))))

(defun appkit-media-lottie-poster (file max-height &optional max-width probe)
  "Return a Canvas poster for local Lottie FILE and queue its first frame.
Fit the intrinsic geometry within MAX-HEIGHT and optional MAX-WIDTH pixels.
Occurrences display their final geometry while the native decoder prepares."
  (when (and (display-graphic-p) (image-type-available-p 'canvas))
    (require 'video-inline)
    (let* ((metadata (or probe (appkit-media-image-probe file)))
           (width (plist-get metadata :width))
           (height (plist-get metadata :height))
           (scale (min (/ (float (max 1 max-height)) height)
                       (if max-width (/ (float (max 1 max-width)) width)
                         most-positive-fixnum)))
           (w (max 1 (round (* width scale))))
           (h (max 1 (round (* height scale))))
           (background (video-background-color)))
      (appkit-media-cached-file-presentation
       (or (plist-get metadata :version) file) (list 'lottie w h background)
       (lambda ()
         (let ((poster (video-canvas-create w h background)))
           (setf (plist-get (cdr poster) :video-static-poster) t)
           (puthash poster (appkit-media--poster-frame-create
                            :canvas poster :copies (make-hash-table :test #'eq :weakness 'key))
                    appkit-media--poster-frames)
           (appkit-media--queue-first-frame
            (appkit-media--thumbnail-create :source file :width w :height h
                                            :fit 'contain :poster poster :background background))
           poster))))))

(defun appkit-media--prepare-file-image (image file options probe)
  "Attach playback OPTIONS to IMAGE, using FILE as the default resource."
  (let* ((options (copy-sequence options))
         (resource (if (plist-member options :resource)
                       (plist-get options :resource)
                     (list (cons 'file file)))))
    (cl-remf options :resource)
    (apply #'appkit-media-image-with-resource image resource
           (append options (list :interaction nil :source-probe
                                 (and (equal file (alist-get 'file resource)) probe))))))

(defun appkit-media-preview-image-from-file
    (file &optional max-width max-height source-size &rest options)
  "Prepare an inline preview from local FILE within a default-scale pixel budget.
MAX-WIDTH and MAX-HEIGHT default to the configured preview limits.  SOURCE-SIZE
is a fallback intrinsic (WIDTH . HEIGHT) when header dimensions are unavailable.
OPTIONS are playback keywords accepted by `appkit-media-image-with-resource'.
:resource overrides the local playback resource, including with nil for
deferred resolution.  Interaction defaults to nil.  Each occurrence gets
its own policy while the underlying descriptor can be shared."
  (let* ((max-width (max 1 (or max-width appkit-media-preview-max-width)))
         (max-height (max 1 (or max-height appkit-media-preview-max-height)))
         (probe (appkit-media-image-probe file))
         (lottie (eq (plist-get probe :format) 'lottie))
         (width (plist-get probe :width))
         (height (plist-get probe :height))
         (size (appkit-media-preview-fit-size
                (or (and width height (cons width height)) source-size (cons max-width max-height))
                max-width max-height))
         (height-spec (if (< (cdr size) (appkit-geometry-base-line-pixel-height))
                          (cdr size)
                        (appkit-media-ch-height-spec (appkit-media--preview-size-rows size))))
         (type (plist-get probe :type))
         (decoder (appkit-media-image-decoder type))
         (key (list 'preview size height-spec decoder image-transform-smoothing
                    (and lottie (fboundp 'video-background-color) (video-background-color))))
         (image
          (appkit-media-cached-file-presentation
           (plist-get probe :version) key
           (lambda ()
             (cond
              (lottie (appkit-media-lottie-poster file (cdr size) (car size) probe))
              ;; A width-limited panorama still reserves a full row.
              ((and width height (< (* (car size) height) (* (cdr size) width))
                    (memq type '(jpeg png gif webp)) (image-type-available-p 'svg)
                    (fboundp 'svg-embed-base-uri-image))
               (appkit-media-raster-poster file (car size) (cdr size) 'contain nil nil
                                            :appkit-media-file-version (plist-get probe :version)))
              (decoder
               (ignore-errors
                 (create-image file decoder nil :height height-spec
                               :max-width (car size) :scale 1.0 :ascent 'center))))))))
    (when-let* ((occurrence (appkit-media--prepare-file-image
                             image file (append (list :preview-size size) options) probe)))
      (setf (plist-get (cdr occurrence) :appkit-media-file-version) (plist-get probe :version))
      occurrence)))

(defun appkit-media-one-line-preview-image-from-file (file &optional max-width fit &rest options)
  "Prepare a one-row thumbnail of local FILE for lazy display.

MAX-WIDTH defaults to two unscaled columns capped by
`appkit-media-preview-max-width'.  FIT is `cover' or `contain'.
Static raster images use a shared transparent rounded poster.  Animated
sources use a bounded asynchronous first-frame Canvas decoder when available.
OPTIONS are forwarded to `appkit-media-image-with-resource'; :resource
overrides the local playback source.  Display the resulting descriptor
with `appkit-media-one-line-image-display-string'."
  (when (and (stringp file) (not (file-remote-p file))
             (file-readable-p file) (file-regular-p file))
    (let* ((file (expand-file-name file))
           (width (max 1 (round (if (numberp max-width) max-width
                                  (min appkit-media-preview-max-width
                                       (* 2 (appkit-geometry-base-column-pixel-width)))))))
           (height (appkit-geometry-base-line-pixel-height))
           (fit (or fit 'cover))
           (probe (appkit-media-image-probe file))
           (type (plist-get probe :type))
           (raster (memq type '(png jpeg gif webp)))
           (canvas (image-type-available-p 'canvas)))
      (unless (memq fit '(cover contain))
        (error "Invalid thumbnail fit: %S" fit))
      (let ((image
             (cond
              ((or (and raster (or canvas (and (not (plist-get probe :animated-p))
                                               (image-type-available-p 'svg)
                                               (fboundp 'svg-embed-base-uri-image))))
                   (and canvas (memq (plist-get probe :format) '(apng webp lottie))))
               (when-let* ((thumbnail (appkit-media--thumbnail-get file width height fit nil probe)))
                 ;; Native Canvas descriptors own their backing store.  Keep the
                 ;; policy on a separate descriptor so rewrapping cannot copy it.
                 (list 'image :type 'pbm :data "P1\n2 2\n0 1\n1 0\n"
                       :width width :height height :scale 1.0
                       :appkit-media-nslices 1 :appkit-media-thumbnail thumbnail)))
              (t
               (when-let* ((decoder (appkit-media-image-decoder type)))
                 (ignore-errors
                   (create-image file decoder nil :height '(1 . ch) :max-width width
                                 :scale 1.0 :appkit-media-nslices 1)))))))
        (appkit-media--prepare-file-image image file (append options (list :fit fit)) probe)))))

(defun appkit-media-normalize-image-bytes (bytes)
  "Strip a stray leading newline before recognized image BYTES."
  (cond
   ((and (stringp bytes)
         (>= (length bytes) 2)
         (eq (aref bytes 0) ?\n)
         (video-source-raster-type bytes 1))
    (substring bytes 1))
   ((and (stringp bytes)
         (>= (length bytes) 3)
         (eq (aref bytes 0) ?\r)
         (eq (aref bytes 1) ?\n)
         (video-source-raster-type bytes 2))
    (substring bytes 2))
   (t bytes)))

(defun appkit-media-bytes-to-extension (bytes fallback-extension)
  "Infer an image extension from BYTES, else return FALLBACK-EXTENSION."
  (or (nth 2 (assq (video-source-raster-type bytes) appkit-media-image-formats))
      fallback-extension))

(provide 'appkit-media-image)

;;; appkit-media-image.el ends here
