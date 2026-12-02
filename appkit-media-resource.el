;;; appkit-media-resource.el --- Media resource API  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;; Author: 0WD0 <me@0wd0.com>
;; Maintainer: 0WD0 <me@0wd0.com>
;; Keywords: lisp, extensions
;; URL: https://github.com/emacs-apps/appkit.el

;;; Commentary:

;; Public entry point for canonical resources, acquisition and presentation.
;; Consumers of one facility can load its individual module directly.

;;; Code:

(require 'appkit-media-source)
(require 'appkit-media-transfer)
(require 'appkit-media-viewer)

(provide 'appkit-media-resource)

;;; appkit-media-resource.el ends here
