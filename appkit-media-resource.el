;;; appkit-media-resource.el --- Atomic media resource acquisition  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;; Author: 0WD0 <me@0wd0.com>
;; Maintainer: 0WD0 <me@0wd0.com>
;; Keywords: lisp, extensions
;; URL: https://github.com/emacs-apps/appkit.el

;;; Commentary:

;; Protocol-neutral resource naming, classification, transfer, opening, and
;; in-Emacs video playback.  Applications adapt their wire objects into the
;; canonical shape constructed by `appkit-media-resource-create': an alist
;; containing only `file', `url', `name', and `mime-type'.  Media opens never
;; fall back to a browser; explicit non-media page links may still use one.

;;; Code:

(require 'browse-url)
(require 'cl-lib)
(require 'dnd)
(require 'plz)
(require 'seq)
(require 'subr-x)
(require 'url-parse)
(require 'appkit-core)
(require 'appkit-media-card)
(require 'appkit-media-image)
(require 'video)

(defcustom appkit-media-video-cache-directory
  (locate-user-emacs-file "appkit-video-cache/")
  "Directory holding complete opportunistic video playback caches.

Remote playback starts immediately.  GStreamer's sparse session cache is
promoted here only if it naturally becomes complete."
  :type 'directory
  :group 'appkit-media)

(defcustom appkit-media-video-cache-policy 'automatic
  "Persistent cache policy for remote video playback.

`automatic' streams immediately and retains the sparse playback cache only
when it becomes complete.  `none' keeps playback buffering session-local."
  :type '(choice (const automatic) (const none))
  :group 'appkit-media)

(defcustom appkit-media-open-file-function #'find-file
  "Function used to open downloaded files and images.

The function receives one local filename."
  :type 'function
  :group 'appkit-media)

(defcustom appkit-media-transfer-concurrency 6
  "Maximum number of shared media transfers active at once."
  :type 'integer
  :group 'appkit-media)

(defconst appkit-media--cache-extensions
  (append (mapcan (lambda (format) (copy-sequence (cddr format)))
                  appkit-media-image-formats)
          '("img"))
  "Media cache extension candidates.")

(defconst appkit-media-image-accept-headers
  '(("Accept" . "image/png,image/webp,image/*;q=0.8,*/*;q=0.1"))
  "HTTP headers used when acquiring image previews.")

(defvar appkit-media--pending-transfers nil
  "FIFO list of remote media transfers waiting to start.")

(defvar appkit-media--pending-transfer-tail nil
  "Last cons of the pending transfer FIFO.")

(defvar appkit-media--active-transfer-count 0
  "Number of remote media transfers currently active.")

(defvar appkit-media--scheduling-transfers-p nil
  "Non-nil while the shared media transfer scheduler is running.")

(defvar appkit-media--inflight-transfers (make-hash-table :test #'equal)
  "Remote resource transfers indexed by their absolute target filename.")

(cl-defstruct (appkit-media--transfer
               (:constructor appkit-media--transfer-create))
  "One atomic remote transfer and all of its interested callers."
  target
  request
  staging-directory
  part-file
  listeners
  process
  active-p
  done-p)

(cl-defstruct (appkit-media--transfer-handle
               (:constructor appkit-media--transfer-handle-create))
  "One caller's independently cancelable interest in a remote transfer."
  transfer
  success
  error
  done-p)

(cl-defstruct (appkit-media-video-session
               (:constructor appkit-media--video-session-create))
  "Canonical application resource metadata around one video.el session."
  resource
  label
  source
  kind
  video-session)

(cl-defstruct (appkit-media-video-inline
               (:constructor appkit-media--video-inline-create))
  "One inline surface borrowing an Appkit video session."
  session
  inline)

(defvar-local appkit-media--video-buffer-session nil
  "Appkit video session borrowed by the current dedicated buffer.")

(defvar-local appkit-media--video-buffer-owner-handle nil
  "Lifecycle handle owning the current dedicated video buffer.")

(defun appkit-media-transfer-p (object)
  "Return non-nil when OBJECT is an appkit media transfer handle."
  (appkit-media--transfer-handle-p object))

(defconst appkit-media-resource-keys '(file url name mime-type)
  "Keys accepted in a canonical appkit media resource.")

(defun appkit-media-url-present-p (url)
  "Return non-nil when URL is a non-empty string."
  (and (stringp url)
       (not (string-empty-p url))))

(defun appkit-media-https-url-p (url)
  "Return non-nil when URL is a curl-config-safe HTTPS URL.

The authority must contain a host and no credentials.  Literal whitespace,
control characters, quotes, and backslashes are rejected before URL parsing
because Plz 0.9 serializes request data through curl's stdin config format."
  (and (appkit-media-url-present-p url)
       (not (string-match-p "[[:space:]\"\\\\]" url))
       (condition-case nil
           (let ((parsed (url-generic-parse-url url)))
             (and (string-equal (url-type parsed) "https")
                  (stringp (url-host parsed))
                  (not (string-empty-p (url-host parsed)))
                  (null (url-user parsed))
                  (null (url-password parsed))))
         (error nil))))

(defun appkit-media--loopback-stream-url-p (url)
  "Return non-nil when URL is a credential-free HTTP URL on loopback.

Local services such as a chat backend's range proxy serve ephemeral
capability URLs there.  They are played directly and never cached."
  (and (appkit-media-url-present-p url)
       (not (string-match-p "[[:space:]\"\\\\]" url))
       (condition-case nil
           (let ((parsed (url-generic-parse-url url)))
             (and (string-equal (url-type parsed) "http")
                  (member (url-host parsed) '("127.0.0.1" "[::1]"))
                  (null (url-user parsed))
                  (null (url-password parsed))))
         (error nil))))

(defun appkit-media--local-or-https-source-p (source)
  "Return non-nil when SOURCE is an existing local file or HTTPS URL."
  (or (appkit-media-https-url-p source)
      (appkit-media-file-present-p source)))

(defun appkit-media--validate-headers (headers)
  "Return HEADERS after validating their curl-config-safe syntax."
  (unless (listp headers)
    (error "Appkit media headers must be an alist"))
  (dolist (header headers)
    (let ((name (and (consp header) (car header)))
          (value (and (consp header) (cdr header))))
      (unless (and (stringp name)
                   (string-match-p
                    "\\`[!#$%&'*+.^_`|~0-9A-Za-z-]+\\'" name)
                   (stringp value)
                   (not (string-match-p "[[:cntrl:]\"\\\\]" value)))
        (error "Appkit media header is unsafe: %S" header))))
  headers)

(defun appkit-media-file-present-p (file)
  "Return non-nil when FILE names an existing regular file."
  (and (stringp file) (file-regular-p file)))

(defun appkit-media-readable-file-p (file)
  "Return non-nil when FILE names a readable regular file."
  (and (appkit-media-file-present-p file)
       (file-readable-p file)))

(defun appkit-media-read-file-name
    (prompt &optional dir default-filename initial)
  "Read and return a readable regular file name using PROMPT.

DIR, DEFAULT-FILENAME, and INITIAL have the same meanings as in
`read-file-name'.  Directories remain navigable completion candidates but
cannot finish the prompt.  The returned value is checked again because some
graphical file dialogs do not enforce `read-file-name' acceptance functions."
  (let* ((base-directory (or dir default-directory))
         (acceptable-p
          (lambda (file)
            (appkit-media-readable-file-p
             (expand-file-name file base-directory))))
         (file
          (read-file-name
           prompt dir default-filename acceptable-p initial)))
    (unless (funcall acceptable-p file)
      (user-error "Media attachment is not a readable regular file: %s" file))
    file))

(defun appkit-media-clipboard-available-p ()
  "Whether this session can acquire clipboard files or image bytes."
  (or (and (display-graphic-p) (fboundp 'gui-get-selection))
      (and (getenv "WAYLAND_DISPLAY") (executable-find "wl-paste"))
      (and (eq system-type 'darwin) (executable-find "pngpaste"))
      (and (getenv "DISPLAY") (executable-find "xclip"))))

(defun appkit-media--clipboard-command (program &rest arguments)
  "Return binary stdout of PROGRAM with ARGUMENTS, or nil on failure."
  (when program
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((coding-system-for-read 'no-conversion))
        (when (and (eq 0 (apply #'call-process program nil (list t nil) nil arguments))
                   (> (buffer-size) 0))
          (buffer-string))))))

(defun appkit-media--clipboard-selection (type)
  "Read clipboard TYPE through native selection or an available platform tool."
  (or (and (display-graphic-p)
           (condition-case nil
               (let* ((selection-coding-system 'no-conversion)
                      (value (gui-get-selection 'CLIPBOARD type)))
                 (and (stringp value) (> (length value) 0) value))
             (error nil)))
      (and (getenv "WAYLAND_DISPLAY")
           (appkit-media--clipboard-command
            (executable-find "wl-paste") "--no-newline" "--type" (symbol-name type)))
      (and (eq system-type 'darwin) (eq type 'image/png)
           (appkit-media--clipboard-command (executable-find "pngpaste") "-"))
      (and (getenv "DISPLAY")
           (appkit-media--clipboard-command
            (executable-find "xclip") "-selection" "clipboard"
            "-t" (symbol-name type) "-o"))))

(defun appkit-media--clipboard-file-paths (uri-list)
  "Return local regular files from URI-LIST, rejecting unusable entries."
  (let (paths)
    (dolist (entry (split-string uri-list "[\r\n\0]" t))
      (let ((uri (string-trim entry)))
        (unless (or (string-empty-p uri) (string-prefix-p "#" uri))
          (let ((path (if (string-prefix-p "file:" uri)
                          (dnd-get-local-file-name uri)
                        (and (file-name-absolute-p uri) uri))))
            (unless (and path (not (file-remote-p path))
                         (appkit-media-readable-file-p path))
              (user-error "Clipboard attachment is not a readable local regular file: %s"
                          uri))
            (push (expand-file-name path) paths)))))
    (nreverse paths)))

(defun appkit-media-clipboard-source ()
  "Acquire clipboard files or image bytes without staging or sending them.

Return (:files PATHS) for local readable regular files, or
(:mime-type MIME :suffix SUFFIX :data BYTES) for a PNG, JPEG or BMP.
BYTES is unibyte.  File URI lists take precedence over images.
Treat this result as immutable.  The caller owns any private temporary
file it creates from BYTES and must retain it through captured sends;
ordinary clipboard files remain user-owned."
  (or (when-let* ((uris (appkit-media--clipboard-selection 'text/uri-list))
                  ((stringp uris))
                  (paths (appkit-media--clipboard-file-paths uris)))
        (list :files paths))
      (cl-loop
       for (type mime suffix) in '((image/png "image/png" ".png")
                                   (image/jpeg "image/jpeg" ".jpg")
                                   (image/bmp "image/bmp" ".bmp"))
       for bytes = (appkit-media--clipboard-selection type)
       when (and (stringp bytes) (> (length bytes) 0))
       return (list :mime-type mime :suffix suffix :data (string-as-unibyte bytes)))
      (user-error "Clipboard has no local files or supported image")))

(defun appkit-media-url-filename (url)
  "Extract a best-effort filename from URL."
  (let* ((base (car (split-string (or url "") "[?#]")))
         (name (file-name-nondirectory base)))
    (and (appkit-media-url-present-p name) name)))

(defun appkit-media-image-file-name-p (filename)
  "Return non-nil when FILENAME looks like an image file."
  (when (stringp filename)
    (let ((ext (file-name-extension (downcase (car (split-string filename "[?#]"))))))
      (and (not (equal ext "img")) (member ext appkit-media--cache-extensions)))))

(defun appkit-media-video-file-name-p (filename)
  "Return non-nil when FILENAME looks like a video file."
  (and (stringp filename)
       (string-match-p
        (rx "." (or "mp4" "mov" "mkv" "webm" "avi" "flv" "m4v")
            string-end)
        (downcase (car (split-string filename "[?#]"))))))

(defun appkit-media-resource-normalize (resource)
  "Validate RESOURCE and return a fresh canonical media resource.

RESOURCE must be an alist whose keys are drawn exclusively from
`appkit-media-resource-keys'.  Each key may occur at most once and each value
must be nil or a non-empty string.  Nil entries are omitted from the returned
alist.  This function deliberately does not translate backend field names;
applications must perform that adaptation at their protocol boundary."
  (unless (listp resource)
    (error "Appkit media resource must be an alist: %S" resource))
  (let (seen normalized)
    (dolist (entry resource)
      (unless (and (consp entry)
                   (memq (car entry) appkit-media-resource-keys))
        (error "Non-canonical appkit media resource entry: %S" entry))
      (let ((key (car entry))
            (value (cdr entry)))
        (when (memq key seen)
          (error "Duplicate appkit media resource key: %S" key))
        (push key seen)
        (unless (or (null value)
                    (and (stringp value) (not (string-empty-p value))))
          (error "Appkit media resource %S must be a non-empty string: %S"
                 key value))
        (when value
          (push (cons key value) normalized))))
    (setq normalized (nreverse normalized))
    (unless (alist-get 'mime-type normalized)
      (when-let* ((mime (appkit-media--resource-lottie-mime normalized)))
        (setf (alist-get 'mime-type normalized) mime)))
    normalized))

(cl-defun appkit-media-resource-create (&key file url name mime-type)
  "Construct a canonical media resource.

FILE and URL identify local and remote representations.  NAME is a display
and filename hint, and MIME-TYPE is an optional Internet media type.  Values
must be nil or non-empty strings.  At least one source is required only by
operations that transfer or open the resource."
  (appkit-media-resource-normalize
   `((file . ,file)
     (url . ,url)
     (name . ,name)
     (mime-type . ,mime-type))))

(defun appkit-media--resource-lottie-mime (resource)
  "Return the Lottie media type declared or detected for RESOURCE."
  (let* ((mime (downcase (or (alist-get 'mime-type resource) "")))
         (file (alist-get 'file resource))
         (name (or (alist-get 'name resource) (alist-get 'url resource) file "")))
    (cond ((member mime '("application/lottie+json" "application/zip+dotlottie")) mime)
          ((string-match-p "\\.lottie\\(?:[?#].*\\)?\\'" (downcase name))
           "application/zip+dotlottie")
          ((and file (appkit-media-file-present-p file))
           (let ((probe (appkit-media-image-probe file t)))
             (when (eq (plist-get probe :format) 'lottie)
               (plist-get probe :mime)))))))

(defun appkit-media-resource-source-format (resource)
  "Return `lottie' for local Lottie content or declared Lottie RESOURCE."
  (when (appkit-media--resource-lottie-mime resource) 'lottie))

(cl-defun appkit-media-resource-poster
    (resource width height &key fit background)
  "Render canonical RESOURCE's immutable first-frame Canvas poster.
Acquire a remote resource first.  The local content selects the decoder.
WIDTH and HEIGHT are destination pixels."
  (let* ((resource (appkit-media-resource-normalize resource))
         (file (alist-get 'file resource)))
    (unless (appkit-media-readable-file-p file)
      (error "Media poster requires an acquired local resource"))
    (video-source-poster file width height
                         :fit fit
                         :background background)))

(defun appkit-media-resource-name (resource)
  "Return the best filename hint from canonical RESOURCE."
  (let* ((resource (appkit-media-resource-normalize resource))
         (file (alist-get 'file resource)))
    (or (alist-get 'name resource)
        (and file (file-name-nondirectory file))
        (appkit-media-url-filename (alist-get 'url resource)))))

(defun appkit-media--validate-kind (kind)
  "Return KIND when it is a supported semantic media kind."
  (unless (memq kind '(image video file))
    (error "Appkit media kind must be image, video, or file: %S" kind))
  kind)

(defun appkit-media-resource-kind (resource &optional kind)
  "Return explicit KIND or infer a supported kind from canonical RESOURCE.

The only valid results are `image', `video', and `file'."
  (let* ((resource (appkit-media-resource-normalize resource))
         (name (appkit-media-resource-name resource))
         (mime-type (downcase (or (alist-get 'mime-type resource) ""))))
    (appkit-media--validate-kind
     (or kind
         (cond
          ((appkit-media-resource-source-format resource) 'image)
          ((string-prefix-p "video/" mime-type) 'video)
          ((string-prefix-p "image/" mime-type) 'image)
          ((appkit-media-video-file-name-p name) 'video)
          ((appkit-media-image-file-name-p name) 'image)
          (t 'file))))))

(defun appkit-media-sanitize-filename (filename)
  "Return a filesystem-safe variant of FILENAME."
  (replace-regexp-in-string
   "[[:cntrl:]/\\]+"
   "_"
   (or filename "media.bin")))

(defun appkit-media-command-arguments (command)
  "Normalize COMMAND into an argument list, or nil when unusable."
  (cond
   ((and (listp command)
         command
         (seq-every-p #'stringp command))
    command)
   ((and (stringp command)
         (not (string-empty-p command)))
    (split-string-and-unquote command))
   (t nil)))

(defun appkit-media-command-runnable-p (command)
  "Return non-nil when COMMAND resolves to an executable program."
  (when-let* ((argv (appkit-media-command-arguments command))
              (program (car argv)))
    (or (and (file-name-absolute-p program)
             (file-executable-p program))
        (executable-find program))))

(defun appkit-media-video-session-live-p (session)
  "Return non-nil when SESSION owns a live video.el session."
  (and (appkit-media-video-session-p session)
       (video-session-live-p
        (appkit-media-video-session-video-session session))))

(defun appkit-media-video-session-player (session)
  "Return SESSION's canonical video.el player."
  (video-session-player
   (appkit-media-video-session-video-session session)))

(defun appkit-media-video-session-close (session)
  "Close SESSION through its video.el presentation lifecycle."
  (when (appkit-media-video-session-p session)
    (video-session-close
     (appkit-media-video-session-video-session session)))
  nil)

(defun appkit-media-video-inline-closed-p (surface)
  "Return non-nil when Appkit video inline SURFACE is closed."
  (or (not (appkit-media-video-inline-p surface))
      (let ((inline (appkit-media-video-inline-inline surface)))
        (or (not (video-inline-p inline))
            (video-inline-closed inline)))))

(defun appkit-media--video-inline-finished
    (surface close-function _inline)
  "Notify CLOSE-FUNCTION after video.el retires Appkit SURFACE."
  (when close-function
    (condition-case error-data
        (funcall close-function surface)
      (error
       (message "Appkit media inline close callback failed: %s"
                (error-message-string error-data))))))

(cl-defun appkit-media-video-inline-create
    (session width height
     &key poster (fit 'contain) buffer anchor
     canvas canvas-width canvas-height
     (destination-x 0) (destination-y 0) (corner-radius 0)
     visible-function alive-function
     activate-function close-function (controls-p t))
  "Create an inline surface borrowing SESSION at WIDTH by HEIGHT.

POSTER, FIT, BUFFER, ANCHOR, CANVAS, CANVAS-WIDTH, CANVAS-HEIGHT,
DESTINATION-X, DESTINATION-Y, CORNER-RADIUS, VISIBLE-FUNCTION,
ALIVE-FUNCTION, and ACTIVATE-FUNCTION carry video.el's presentation contracts.
CONTROLS-P nil leaves Canvas pointer interaction to the host rather than
transport controls.
Audio state remains on SESSION's player.
CLOSE-FUNCTION is called once with the returned surface after it closes."
  (unless (appkit-media-video-session-live-p session)
    (error "Cannot create an inline surface for a closed video session"))
  (when (and close-function (not (functionp close-function)))
    (error "Appkit inline video close function is not callable"))
  (let* ((surface (appkit-media--video-inline-create :session session))
         (video-session
          (appkit-media-video-session-video-session session)))
    (condition-case error-data
        (let ((inline
                (video-session-inline-create
                 video-session width height
                 :poster poster
                 :fit fit
                 :corner-radius corner-radius
                 :controls-p controls-p
                 :buffer buffer
                 :anchor anchor
                 :canvas canvas
                 :canvas-width canvas-width
                 :canvas-height canvas-height
                 :destination-x destination-x
                 :destination-y destination-y
                 :visible-function visible-function
                 :alive-function alive-function
                 :activate-function activate-function
                 :close-function
                 (lambda (inline)
                   (appkit-media--video-inline-finished
                    surface close-function inline)))))
          (setf (appkit-media-video-inline-inline surface) inline)
          surface)
      ((error quit)
       (when (zerop (video-session-presentation-count video-session))
         (video-session-close video-session))
       (signal (car error-data) (cdr error-data))))))

(defun appkit-media-video-inline-play (surface)
  "Start or resume Appkit video inline SURFACE."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-play (appkit-media-video-inline-inline surface))
  surface)

(defun appkit-media-video-inline-toggle (surface)
  "Toggle playback for Appkit video inline SURFACE."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-toggle-occurrence (appkit-media-video-inline-inline surface))
  surface)

(defun appkit-media-video-inline-muted-p (surface)
  "Return Appkit video inline SURFACE's canonical mute state."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-muted-p (appkit-media-video-inline-inline surface)))

(defun appkit-media-video-inline-toggle-muted (surface)
  "Toggle Appkit video inline SURFACE's canonical mute state."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-toggle-muted (appkit-media-video-inline-inline surface))
  surface)

(defun appkit-media-video-inline-toggle-loop (surface)
  "Toggle looping for Appkit video inline SURFACE without changing playback."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-toggle-loop (appkit-media-video-inline-inline surface))
  surface)

(defun appkit-media-video-inline-set-muted (surface muted)
  "Set Appkit video inline SURFACE audio MUTED state."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-set-muted (appkit-media-video-inline-inline surface) muted)
  surface)

(defun appkit-media-video-inline-bind-controls (surface map)
  "Bind Appkit video inline SURFACE transport controls into MAP."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-bind-controls (appkit-media-video-inline-inline surface) map)
  surface)

(defun appkit-media-video-inline-close (surface)
  "Close Appkit video inline SURFACE."
  (when (and (appkit-media-video-inline-p surface)
             (not (appkit-media-video-inline-closed-p surface)))
    (video-inline-close (appkit-media-video-inline-inline surface)))
  nil)

(defun appkit-media--kill-video-buffer (buffer)
  "Kill video viewer BUFFER when it is still live."
  (when (buffer-live-p buffer)
    (kill-buffer buffer)))

(defun appkit-media--release-video-buffer-session ()
  "Release Appkit owner metadata for the current video.el presentation."
  (when-let* ((handle appkit-media--video-buffer-owner-handle))
    (setq appkit-media--video-buffer-owner-handle nil)
    (when (appkit-handle-alive-p handle)
      (appkit-retire-handle handle)))
  (setq appkit-media--video-buffer-session nil))

(cl-defun appkit-media-present-video-session
    (session &optional client-label
     &key owner buffer start display-function)
  "Present SESSION in a dedicated media buffer without replacing its player.

CLIENT-LABEL names a generated BUFFER.  OWNER owns that buffer when non-nil.
START explicitly requests playback; nil preserves the shared player's exact
state.  DISPLAY-FUNCTION is forwarded to video.el."
  (let* ((label (or client-label
                    (appkit-media-video-session-label session)
                    "media"))
         (kind (appkit-media-video-session-kind session))
         (buffer (or (and (buffer-live-p buffer) buffer)
                     (generate-new-buffer
                      (format "*%s %s*" label
                              (if (eq kind 'image) "Image" "Video")))))
         handle
         opened-p)
    (unless (or (null owner) (appkit-owner-live-p owner))
      (user-error "%s: media owner is no longer live" label))
    (unless (appkit-media-video-session-live-p session)
      (error "%s: %s session is closed" label kind))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (if (eq appkit-media--video-buffer-session session)
                (setq handle appkit-media--video-buffer-owner-handle)
              (appkit-media--release-video-buffer-session)))
          (when (and owner (not handle))
            (setq handle
                  (appkit-register-handle
                   owner 'buffer buffer #'appkit-media--kill-video-buffer)))
          (let ((opened
                 (video-session-present
                  (appkit-media-video-session-video-session session)
                  :buffer buffer
                  :display-function display-function)))
            (unless (and (eq opened buffer)
                         (buffer-live-p buffer)
                         (or (null owner) (appkit-owner-live-p owner)))
              (error "%s: video.el did not return its live viewer buffer"
                     label)))
          (with-current-buffer buffer
            (setq-local video-quit-function #'kill-current-buffer
                        appkit-media--video-buffer-session session
                        appkit-media--video-buffer-owner-handle handle)
            (add-hook 'kill-buffer-hook
                      #'appkit-media--release-video-buffer-session nil t)
            (add-hook 'change-major-mode-hook
                      #'appkit-media--release-video-buffer-session nil t))
          (when start
            (video-player-play
             (appkit-media-video-session-player session)))
          (setq opened-p t)
          (if (eq kind 'image)
              (message
               "%s: viewing %s image in Emacs"
               label
               (if (appkit-media-file-present-p
                    (appkit-media-video-session-source session))
                   "local" "remote"))
            (message
             "%s: %s video in Emacs"
             label
             (if (appkit-media-file-present-p
                  (appkit-media-video-session-source session))
                 "playing local"
               "streaming")))
          buffer)
      (unless opened-p
        (when (buffer-live-p buffer)
          (kill-buffer buffer))
        (when (and handle (appkit-handle-alive-p handle))
          (appkit-retire-handle handle))))))

(cl-defun appkit-media-present-video-inline
    (surface &optional client-label
     &key owner buffer display-function)
  "Present inline SURFACE in a dedicated buffer without changing playback.
Reuse its last presentation while that buffer still shows the same player,
unless BUFFER is supplied.  Prepare the inline target without starting it so
both presentations can display subsequent playback.
CLIENT-LABEL, OWNER, BUFFER, and DISPLAY-FUNCTION have the same meanings as in
`appkit-media-present-video-session'."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Cannot present a closed Appkit inline video surface"))
  (let* ((inline (appkit-media-video-inline-inline surface))
         (session (appkit-media-video-inline-session surface))
         (previous (video-inline-presentation-buffer inline)))
    (video-inline-prepare inline)
    (setq buffer
          (appkit-media-present-video-session
           session client-label
           :owner owner
           :buffer (or buffer
                       (and (buffer-live-p previous)
                            (eq (buffer-local-value 'video--buffer-player previous)
                                (appkit-media-video-session-player session))
                            (eq (buffer-local-value 'video--buffer-session previous)
                                (appkit-media-video-session-video-session session))
                            previous))
           :start nil
           :display-function display-function))
    (setf (video-inline-presentation-buffer inline) buffer)
    buffer))

(cl-defun appkit-media-video-session-create
    (resource &optional client-label
     &key owner cache-key cache-directory cache-update-function
     (cache-policy appkit-media-video-cache-policy) muted loop live
     request-headers kind
     (animation-loop-policy video-animation-loop-policy))
  "Create one Appkit playback session for canonical RESOURCE.

KIND is `video' or `image'; omitted, Lottie selects `image', otherwise `video'.
The local content selects the decoder.  ANIMATION-LOOP-POLICY is captured
by the player; ordinary sources default to their file policy.
CLIENT-LABEL identifies errors and messages.  OWNER limits video cache callbacks
to a live Appkit lifecycle.  CACHE-KEY and CACHE-DIRECTORY select persistent
progressive video playback storage.  Automatic CACHE-POLICY retains only a
complete video cache; none leaves buffering session-local.  Images do not use
the persistent video cache regardless of CACHE-POLICY.  CACHE-UPDATE-FUNCTION
receives a canonical resource copy after a complete video cache is retained.
MUTED controls the initial player audio state.  LOOP requests explicit
looping and is deferred until the player reports seekability.  LIVE enforces
live-stream semantics for videos; REQUEST-HEADERS are transport headers and
do not become part of RESOURCE identity.  Lottie requires an acquired local
FILE.
The caller must promptly create an inline or
dedicated surface, or close the returned session."
  (let* ((label (or client-label "media"))
         (resource (appkit-media-resource-normalize resource))
         (file (alist-get 'file resource))
         (url (alist-get 'url resource))
         (format (appkit-media-resource-source-format resource))
         (kind (or kind (if (eq format 'lottie) 'image 'video)))
         source
         cache-file
         cache-complete-function)
    (unless (memq kind '(image video))
      (user-error "%s: invalid media player kind: %S" label kind))
    (when (and format (not (appkit-media-file-present-p file)))
      (user-error "%s: Lottie playback requires an acquired local file" label))
    (unless (or (null owner) (appkit-owner-live-p owner))
      (user-error "%s: media owner is no longer live" label))
    (unless (memq cache-policy '(automatic none))
      (user-error "%s: invalid video cache policy: %S" label cache-policy))
    (cl-labels
        ((remember-cache
           (_player local-file)
           (when (or (null owner) (appkit-owner-live-p owner))
             (setf (alist-get 'file resource nil nil #'eq) local-file)
             (when (functionp cache-update-function)
               (funcall cache-update-function (copy-tree resource)))
             (message "%s: retained complete video playback cache" label))))
      (cond
       ((appkit-media-file-present-p file)
        (setq source file))
       ((and (eq kind 'video) (appkit-media--loopback-stream-url-p url))
        (setq source url))
       ((appkit-media-https-url-p url)
        (if (or (eq kind 'image) (eq cache-policy 'none))
            (setq source url)
          (setq cache-file
                (appkit-media--video-cache-target
                 (or cache-key (format "video-url:%s" url))
                 (or cache-directory
                     appkit-media-video-cache-directory)))
          (if (appkit-media-file-present-p cache-file)
              (progn
                (remember-cache nil cache-file)
                (setq source cache-file
                      cache-file nil))
            (setq source url
                  cache-complete-function #'remember-cache))))
       (t
        (user-error "%s: %s resource has neither local file nor playable URL"
                    label kind)))
      (appkit-media--video-session-create
       :resource resource
       :label label
       :source source
       :kind kind
       :video-session
       (video-session-create
        source
        :kind kind
        :animation-loop-policy animation-loop-policy
        :muted muted
        :loop loop
        :live live
        :auto-close t
        :request-headers request-headers
        :cache-file cache-file
        :cache-complete-function cache-complete-function)))))

(cl-defun appkit-media-play-video-file
    (path &optional client-label &key owner)
  "Play local PATH for CLIENT-LABEL, optionally lifecycle-owned by OWNER."
  (let ((label (or client-label "media")) session opened-p)
    (unless (appkit-media-file-present-p path)
      (user-error "%s: local video file does not exist: %s" label path))
    (unwind-protect
        (prog1
            (appkit-media-present-video-session
             (setq session
                   (appkit-media-video-session-create
                    (appkit-media-resource-create
                     :file path
                     :name (file-name-nondirectory path))
                    label
                    :owner owner))
             label
             :owner owner
             :start t)
          (setq opened-p t))
      (unless opened-p
        (appkit-media-video-session-close session)))))

(defun appkit-media-open-file (file)
  "Open local FILE, using Canvas for native animation content."
  (unless (appkit-media-file-present-p file)
    (user-error "Media: local file does not exist: %s" file))
  (when-let* ((buffer (get-file-buffer file)))
    (with-current-buffer buffer
      (unless (buffer-modified-p)
        (set-visited-file-modtime))))
  (if (or (video-source-format file)
          (appkit-media--file-animated-p file))
      (video-open file :kind 'image)
    (funcall appkit-media-open-file-function file)))

(defun appkit-media-add-open-url-properties (start end url)
  "Attach mouse and keyboard handlers to open URL between START and END."
  (when (and (appkit-media-url-present-p url)
             (< start end))
    (appkit-media-add-action-properties
     start end
     (lambda () (browse-url url t))
     (format "Open media: %s" url))))

(defun appkit-media-image-cache-existing-file (cache-base)
  "Return an existing image cache file rooted at CACHE-BASE, or nil."
  (seq-find
   #'file-exists-p
   (mapcar (lambda (extension) (format "%s.%s" cache-base extension))
           appkit-media--cache-extensions)))

(defun appkit-media--delete-open-cache-files (cache-base &optional keep)
  "Delete cached media files rooted at CACHE-BASE except KEEP."
  (dolist (extension appkit-media--cache-extensions)
    (let ((file (format "%s.%s" cache-base extension)))
      (when (and (file-exists-p file)
                 (not (and keep
                           (string-equal (expand-file-name file)
                                         (expand-file-name keep)))))
        (ignore-errors (delete-file file))))))

(defun appkit-media--read-file-prefix (file limit)
  "Return up to LIMIT literal bytes from FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil 0 limit)
    (buffer-string)))

(defun appkit-media-transfer-http-status (reason)
  "Return the HTTP status attached to transfer failure REASON, if available."
  (and (stringp reason) (> (length reason) 0)
       (get-text-property 0 'appkit-media-http-status reason)))

(defun appkit-media--async-error-text (error-data)
  "Return a readable message for asynchronous ERROR-DATA."
  (cond
   ((plz-error-p error-data)
    (if-let* ((response (plz-error-response error-data))
              (status (plz-response-status response)))
        (propertize (format "HTTP %s" status) 'appkit-media-http-status status)
      (or (plz-error-message error-data) (format "Transfer failed: %s" (plz-error-curl-error error-data)))))
   ((stringp error-data) error-data)
   (t (condition-case nil
          (error-message-string error-data)
        ((error quit) (format "%s" error-data))))))

(defun appkit-media--transfer-staging (target)
  "Create and return an exclusive staging directory beside TARGET."
  (let* ((directory (or (file-name-directory target) default-directory))
         (prefix (expand-file-name
                  (format ".%s.part-" (file-name-nondirectory target))
                  directory)))
    (make-temp-file prefix t)))

(defun appkit-media--cleanup-transfer (transfer)
  "Delete partial state belonging to TRANSFER."
  (when-let* ((part (appkit-media--transfer-part-file transfer)))
    (when (file-exists-p part)
      (ignore-errors (delete-file part))))
  (when-let* ((directory
               (appkit-media--transfer-staging-directory transfer)))
    (when (file-directory-p directory)
      (ignore-errors (delete-directory directory t)))))

(defun appkit-media--invoke-transfer-callback (callback side value)
  "Invoke CALLBACK for SIDE with VALUE while isolating errors and quits."
  (when (functionp callback)
    (condition-case err
        (funcall callback value)
      ((error quit)
       (message "Appkit media %s callback failed: %s"
                side (appkit-media--async-error-text err))))))

(defun appkit-media--notify-transfer-handle (handle side value)
  "Notify caller HANDLE on SIDE with VALUE exactly once."
  (unless (appkit-media--transfer-handle-done-p handle)
    (setf (appkit-media--transfer-handle-done-p handle) t)
    (let ((callback (if (eq side 'success)
                        (appkit-media--transfer-handle-success handle)
                      (appkit-media--transfer-handle-error handle))))
      (setf (appkit-media--transfer-handle-transfer handle) nil
            (appkit-media--transfer-handle-success handle) nil
            (appkit-media--transfer-handle-error handle) nil)
      (appkit-media--invoke-transfer-callback callback side value))))

(defun appkit-media--add-transfer-handle (transfer success error)
  "Add and return a caller handle on TRANSFER for SUCCESS and ERROR."
  (let ((handle (appkit-media--transfer-handle-create
                 :transfer transfer
                 :success success
                 :error error)))
    (push handle (appkit-media--transfer-listeners transfer))
    handle))

(defun appkit-media--finish-transfer (transfer side value)
  "Finish TRANSFER on SIDE and broadcast VALUE exactly once."
  (unless (appkit-media--transfer-done-p transfer)
    (setf (appkit-media--transfer-done-p transfer) t)
    (let ((target (appkit-media--transfer-target transfer))
          (listeners (nreverse (appkit-media--transfer-listeners transfer))))
      (setf (appkit-media--transfer-listeners transfer) nil)
      (when (eq transfer (gethash target appkit-media--inflight-transfers))
        (remhash target appkit-media--inflight-transfers))
      (appkit-media--cleanup-transfer transfer)
      (dolist (handle listeners)
        (appkit-media--notify-transfer-handle handle side value)))))

(defun appkit-media--commit-transfer (transfer)
  "Atomically commit TRANSFER, or report its commit failure."
  (condition-case err
      (let ((part (appkit-media--transfer-part-file transfer))
            (target (appkit-media--transfer-target transfer)))
        (unless (file-regular-p part)
          (error "Remote transfer produced no regular partial file"))
        (appkit-media--finish-transfer
         transfer 'success
         (appkit-media--publish-file part target (appkit-media--transfer-request transfer))))
    ((error quit)
     (appkit-media--finish-transfer
      transfer 'error (appkit-media--async-error-text err)))))

(defun appkit-media--release-active-transfer (transfer)
  "Release TRANSFER's active scheduler slot exactly once."
  (when (appkit-media--transfer-active-p transfer)
    (setf (appkit-media--transfer-active-p transfer) nil)
    (setq appkit-media--active-transfer-count
          (max 0 (1- appkit-media--active-transfer-count)))))

(defun appkit-media--remote-transfer-succeeded (transfer _file)
  "Finish a successful remote TRANSFER producing _FILE."
  (unless (appkit-media--transfer-done-p transfer)
    (appkit-media--release-active-transfer transfer)
    (appkit-media--commit-transfer transfer))
  (appkit-media--schedule-transfers))

(defun appkit-media--remote-transfer-failed (transfer error-data)
  "Finish a failed remote TRANSFER with ERROR-DATA."
  (unless (appkit-media--transfer-done-p transfer)
    (appkit-media--release-active-transfer transfer)
    (appkit-media--finish-transfer
     transfer 'error (appkit-media--async-error-text error-data)))
  (appkit-media--schedule-transfers))

(defun appkit-media--download (request part success failure)
  "Start the HTTPS GET described by REQUEST and write its response to PART."
  (let* ((redirects (plist-get request :allow-redirects))
         (limit (plist-get request :max-filesize))
         (plz-curl-default-args
          (append '("--disable" "--silent" "--compressed" "--globoff")
                  (when redirects '("--location"))
                  '("--proto" "=https" "--proto-redir" "=https" "--max-redirs")
                  (list (if redirects "5" "0"))
                  (when limit (list "--max-filesize" (number-to-string limit))))))
    (plz 'get (plist-get request :url)
      :headers (copy-tree (plist-get request :headers))
      :as (list 'file part) :noquery t :timeout (plist-get request :max-time)
      :then success :else failure)))

(defun appkit-media--start-transfer (transfer)
  "Start pending remote TRANSFER, containing setup errors locally."
  (setf (appkit-media--transfer-active-p transfer) t)
  (cl-incf appkit-media--active-transfer-count)
  (condition-case err
      (setf (appkit-media--transfer-process transfer)
            (appkit-media--download
             (appkit-media--transfer-request transfer)
             (appkit-media--transfer-part-file transfer)
             (lambda (file) (appkit-media--remote-transfer-succeeded transfer file))
             (lambda (reason) (appkit-media--remote-transfer-failed transfer reason))))
    ((error quit)
     (appkit-media--release-active-transfer transfer)
     (appkit-media--finish-transfer
      transfer 'error (appkit-media--async-error-text err)))))

(defun appkit-media--schedule-transfers ()
  "Start pending media transfers up to the configured global limit."
  (unless appkit-media--scheduling-transfers-p
    (let ((appkit-media--scheduling-transfers-p t)
          (limit (max 1 appkit-media-transfer-concurrency)))
      (while (and appkit-media--pending-transfers
                  (< appkit-media--active-transfer-count limit))
        (let ((transfer (pop appkit-media--pending-transfers)))
          (unless appkit-media--pending-transfers
            (setq appkit-media--pending-transfer-tail nil))
          (unless (appkit-media--transfer-done-p transfer)
            (appkit-media--start-transfer transfer)))))))

(defun appkit-media--enqueue-transfer (transfer)
  "Append remote TRANSFER to the shared scheduler."
  (let ((cell (list transfer)))
    (if appkit-media--pending-transfers
        (setcdr appkit-media--pending-transfer-tail cell)
      (setq appkit-media--pending-transfers cell))
    (setq appkit-media--pending-transfer-tail cell))
  (appkit-media--schedule-transfers))

(defun appkit-media--cancel-underlying-transfer (transfer)
  "Cancel TRANSFER after its last interested caller detached."
  (unless (appkit-media--transfer-done-p transfer)
    (setq appkit-media--pending-transfers
          (delq transfer appkit-media--pending-transfers))
    (when (eq (car appkit-media--pending-transfer-tail) transfer)
      (setq appkit-media--pending-transfer-tail (last appkit-media--pending-transfers)))
    (appkit-media--release-active-transfer transfer)
    (when-let* ((process (appkit-media--transfer-process transfer))
                ((process-live-p process)))
      (delete-process process))
    (appkit-media--finish-transfer transfer 'error "transfer canceled")
    (appkit-media--schedule-transfers)))

(defun appkit-media-cancel-transfer (handle)
  "Cancel one opaque caller HANDLE returned by the transfer API.

Other callers sharing the same byte-identical transfer remain attached.  The
underlying request is canceled only after its final caller detaches."
  (unless (appkit-media--transfer-handle-p handle)
    (error "Appkit media transfer handle is invalid: %S" handle))
  (unless (appkit-media--transfer-handle-done-p handle)
    (let ((transfer (appkit-media--transfer-handle-transfer handle)))
      (when transfer
        (setf (appkit-media--transfer-listeners transfer)
              (delq handle (appkit-media--transfer-listeners transfer))))
      (appkit-media--notify-transfer-handle
       handle 'error "transfer canceled")
      (when (and transfer
                 (null (appkit-media--transfer-listeners transfer)))
        (appkit-media--cancel-underlying-transfer transfer))
      t)))

(defun appkit-media--check-file-limit (file limit)
  (when (and limit (> (file-attribute-size (file-attributes file)) limit))
    (error "Media exceeds the %d byte limit" limit)))

(defun appkit-media--validate-transfer-file (file request)
  (when-let* ((validate (plist-get request :validate-file)))
    (unless (funcall validate file)
      (error "Downloaded content failed validation"))))

(defun appkit-media--publish-file (part target request)
  "Publish staged PART to TARGET according to REQUEST's cache policy."
  (appkit-media--check-file-limit part (plist-get request :max-filesize))
  (appkit-media--validate-transfer-file part request)
  (if-let* ((image-cache (plist-get request :image-cache)))
      (pcase-let* ((`(,base ,fallback ,validate) image-cache)
                   (prefix (appkit-media--normalize-image-cache-file part))
                   (extension (appkit-media-bytes-to-extension prefix fallback))
                   (final (concat base "." extension)))
        (when (and validate (not (appkit-media-image-file-supported-p part)))
          (error "Downloaded content is not a supported image"))
        (rename-file part final t)
        (appkit-media--delete-open-cache-files base final)
        final)
    (rename-file part target t)
    target))

(defun appkit-media--copy-local-resource-atomically (file target request)
  "Stage FILE beside TARGET before applying REQUEST's publication policy."
  (appkit-media--check-file-limit file (plist-get request :max-filesize))
  (if (and (null (plist-get request :image-cache)) (file-exists-p target) (file-equal-p file target))
      (progn (appkit-media--validate-transfer-file target request) target)
    (let* ((directory (appkit-media--transfer-staging target))
           (part (expand-file-name "copy.part" directory)))
      (unwind-protect
          (progn
            (copy-file file part)
            (appkit-media--publish-file part target request))
        (delete-directory directory t)))))

(cl-defun appkit-media-copy-or-download-resource-async
    (resource target success error &key headers max-filesize max-time (allow-redirects t) validate-file)
  "Atomically copy or download canonical RESOURCE into TARGET.

Remote bytes are written to an exclusive partial file beside TARGET and only
become visible at TARGET through an atomic, overwriting rename.  Concurrent
requests share work only when target, source, and headers all match; a
different source targeting an active destination is rejected.  Each caller
receives an independently cancelable handle.  Local copies complete
synchronously and return nil.  SUCCESS receives the completed target path;
ERROR receives a readable reason.  MAX-FILESIZE bounds bytes, MAX-TIME
bounds seconds, and nil ALLOW-REDIRECTS disables all redirect following.
VALIDATE-FILE must accept the staged file before publication when supplied."
  (appkit-media--acquire-file resource target success error headers
                              max-filesize max-time allow-redirects nil validate-file))

(defun appkit-media--acquire-file
    (resource target success error headers max-filesize max-time allow-redirects image-cache &optional validate-file)
  "Acquire RESOURCE with the supplied transfer and publication policy."
  (unless (functionp success)
    (error "Appkit media SUCCESS callback must be a function"))
  (unless (functionp error)
    (error "Appkit media ERROR callback must be a function"))
  (appkit-media--validate-headers headers)
  (when (and max-filesize (not (and (integerp max-filesize) (> max-filesize 0))))
    (error "MAX-FILESIZE must be a positive byte count"))
  (when (and max-time (not (and (numberp max-time) (> max-time 0))))
    (error "MAX-TIME must be a positive duration"))
  (let* ((resource (appkit-media-resource-normalize resource))
         (target (expand-file-name target))
         (file (alist-get 'file resource))
         (url (alist-get 'url resource))
         (request (list :url url :headers (copy-tree headers)
                        :max-filesize max-filesize :max-time max-time
                        :allow-redirects allow-redirects :image-cache image-cache
                        :validate-file validate-file))
         (existing (gethash target appkit-media--inflight-transfers)))
    (condition-case err
        (progn
          (when (and (appkit-media-url-present-p url)
                     (not (appkit-media-file-present-p file))
                     (not (appkit-media-https-url-p url)))
            (error "Remote media URL must use HTTPS"))
          (make-directory
           (or (file-name-directory target) default-directory) t)
          (cond
           ((appkit-media-file-present-p file)
            (if existing
                (appkit-media--invoke-transfer-callback
                 error 'error
                 "target already has an active transfer from another source")
              (appkit-media--invoke-transfer-callback
               success 'success
               (appkit-media--copy-local-resource-atomically file target request)))
            nil)
           ((appkit-media-url-present-p url)
            (if existing
                (if (equal request (appkit-media--transfer-request existing))
                    (appkit-media--add-transfer-handle
                     existing success error)
                  (appkit-media--invoke-transfer-callback
                   error 'error
                   "target already has an active transfer from another source")
                  nil)
              (let* ((staging-directory
                      (appkit-media--transfer-staging target))
                     (part (expand-file-name "download.part"
                                             staging-directory))
                     (transfer
                      (appkit-media--transfer-create
                       :target target
                       :request request
                       :staging-directory staging-directory
                       :part-file part))
                     handle
                     handed-off-p)
                (unwind-protect
                    (progn
                      (setq handle
                            (appkit-media--add-transfer-handle
                             transfer success error))
                      (puthash target transfer
                               appkit-media--inflight-transfers)
                      (appkit-media--enqueue-transfer transfer)
                      (setq handed-off-p t)
                      handle)
                  (unless handed-off-p
                    (setf (appkit-media--transfer-listeners transfer) nil)
                    (appkit-media--cancel-underlying-transfer transfer))))))
           (t
            (appkit-media--invoke-transfer-callback
             error 'error "resource has neither local file nor URL")
            nil)))
      ((error quit)
       (appkit-media--invoke-transfer-callback
        error 'error (appkit-media--async-error-text err))
       nil))))

(defun appkit-media--normalize-image-cache-file (file)
  "Remove a spurious leading newline from staged FILE and return its prefix."
  (let* ((prefix (appkit-media--read-file-prefix file 64))
         (normalized (appkit-media-normalize-image-bytes prefix))
         (skip (- (length prefix) (length normalized))))
    (when (> skip 0)
      (let ((end (file-attribute-size (file-attributes file)))
            (part (make-temp-file (concat file "."))))
        (unwind-protect
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (let ((coding-system-for-write 'binary))
                (while (< skip end)
                  (let ((next (min end (+ skip (* 256 1024)))))
                    (erase-buffer)
                    (insert-file-contents-literally file nil skip next)
                    (write-region (point-min) (point-max) part t 'silent)
                    (setq skip next))))
              (rename-file part file t))
          (when (file-exists-p part) (delete-file part)))))
    normalized))

(defun appkit-media-image-file-supported-p (file)
  "Return non-nil if FILE has an image header supported by a local decoder."
  (let* ((probe (appkit-media-image-probe file t))
         (format (plist-get probe :format))
         (type (plist-get probe :type)))
    (if (eq format 'lottie)
        (ignore-errors (video-source-lottie-metadata file))
      (and (appkit-media-image-decoder type)
           (or (not (memq format '(jpeg png gif webp apng)))
               (and (> (or (plist-get probe :width) 0) 0)
                    (> (or (plist-get probe :height) 0) 0)))))))

(cl-defun appkit-media-cache-image-resource-async
    (resource cache-base success error &key headers max-filesize max-time
              (allow-redirects t) validate-image)
  "Acquire image RESOURCE and publish one file below CACHE-BASE atomically.
SUCCESS receives the final path, ERROR a readable reason.  VALIDATE-IMAGE
requires a supported content header before replacing a cached image.
MAX-FILESIZE, MAX-TIME and ALLOW-REDIRECTS govern the underlying transfer."
  (unless (and (stringp cache-base) (not (string-empty-p cache-base)))
    (error "Appkit media CACHE-BASE must be a non-empty string"))
  (let* ((resource (appkit-media-resource-normalize resource))
         (cache-base (expand-file-name cache-base))
         (name (appkit-media-resource-name resource))
         (hint (downcase (or (and name (file-name-extension name)) "img")))
         (extension (cond ((equal (alist-get 'mime-type resource) "application/zip+dotlottie")
                           "lottie")
                          ((member hint appkit-media--cache-extensions) hint)
                          (t "img"))))
    (appkit-media--acquire-file
     resource (concat cache-base ".img") success error
     (or headers appkit-media-image-accept-headers) max-filesize max-time
     allow-redirects (list cache-base extension validate-image))))

(defun appkit-media--video-cache-target (cache-key cache-directory)
  "Return stable video target for CACHE-KEY in CACHE-DIRECTORY."
  (unless (and (stringp cache-directory)
               (not (string-empty-p cache-directory)))
    (user-error "Media: video cache directory is required"))
  (expand-file-name
   (md5 (format "%s" cache-key))
   (expand-file-name "video" cache-directory)))

(provide 'appkit-media-resource)

;;; appkit-media-resource.el ends here
