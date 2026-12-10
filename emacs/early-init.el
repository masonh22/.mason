;; -*- lexical-binding: t; -*-

(defun mason-avoid-initial-flash-of-light ()
  "Avoid flash of light when starting Emacs"
  (progn
    (setq mode-line-format nil)
    (set-face-attribute 'default nil :background "#21242b" :foreground "#5b6268")
    (set-face-attribute 'mode-line nil :background "#21242b" :foreground "#5b6268" :box 'unspecified)
    ))

(mason-avoid-initial-flash-of-light)

(setq use-package-expand-minimally t
      use-package-always-ensure t
      package-native-compile t
      package-enable-at-startup nil ; handled in config-mason.el
      package-archives '(("gnu-elpa" . "https://elpa.gnu.org/packages/")
                         ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                         ("melpa" . "https://melpa.org/packages/"))
      package-archive-priorities '(("gnu-elpa" . 3)
                                   ("nongnu" . 2)
                                   ("melpa" . 1)))

;; For MacOS: use a transparent titlebar
(add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
