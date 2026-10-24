;;; cmf-enhancements.el --- Adds enhancements to Emacs -*- lexical-binding: t; -*-
;; ====================================================================
;;;
;; Copyright (c) 2024 Christopher M. Fuhrman
;; All rights reserved.
;;
;; This program is free software; you can redistribute it and/or
;; modify it under terms of the Simplified BSD License (also
;; known as the "2-Clause License" or "FreeBSD License".)
;;
;; Created Thu Jun 13 20:03:41 2024 PDT
;;
;; ====================================================================

;;; Commentary:
;;
;;  Contains macros and customizations that change behavior or enhance
;;  functionality.
;;

;;; Code:

(require 'cmf-ide)
(require 'cmf-ui)
(require 'cmf-variables)

;;
;; Macros
;;

(fset 'yes-or-no-p
      'y-or-n-p)

(fset 'align-on-equal
      [?\M-x ?a ?l ?i ?g ?n ?- ?r ?e ?g tab return ?= ?\[ ?^ ?> ?\] return])

(fset 'align-on-hash-arrow
      [?\M-x ?a ?l ?i ?g ?n ?- ?r ?e ?g tab return ?= ?> return])

(fset 'align-on-dollar-sign
      [?\M-x ?a ?l ?i ?g ?n ?- ?r ?e ?g return ?\\ ?$ return])

;;
;; Keybindings
;;

(global-set-key [?\C-x ?\C-k ?0] 'normal-erase-is-backspace-mode)
(global-set-key [?\C-x ?\C-k ?1] 'delete-trailing-whitespace)
(global-set-key [?\C-x ?\C-k ?2] 'align-on-equal)
(global-set-key [?\C-x ?\C-k ?3] 'align-on-hash-arrow)
(global-set-key [?\C-x ?\C-k ?4] 'align-on-dollar-sign)

;;
;; Mode customization
;;

(add-hook 'text-mode-hook 'auto-fill-mode)
(add-hook 'text-mode-hook 'footnote-mode)
(add-hook 'text-mode-hook
          (lambda ()
            (setq fill-column 80)))

;;
;; Behavior
;;

;; GNU/Linux systems typically have GNU coreutils installed, so pass
;; the --dired flag to ls since GNU ls supports that
(if (eq system-type 'gnu/linux)
    (setq dired-listing-switches "-alh --dired --group-directories-first")
  (setq dired-listing-switches "-alh")
  )

;; Disable native Ispell functions to favor cape
(if (not (version< emacs-version "30.1"))
    (setq text-mode-ispell-word-completion nil)
  )

;;
;; Packages
;;

(use-package accent
  :ensure t

  :bind ("C-c C-a" . accent-menu)
  )

(use-package dictionary
  ;; This is a built-in mode on GNU Emacs >= 28.1

  :custom
  (dictionary-server "dict.org")

  :init
  ;; dictionary is a built in as of Emacs 28.1, so only install if
  ;; necessary
  (if (and (version< emacs-version "28.1")
           (not (package-installed-p 'dictionary)))
      (package-install 'dictionary)
    )
  )

;; WARN: This configuration will *not* work without an API key.  To
;;       obtain a license key, visit https://platform.anthropic.com/.
;;
;; Resources:
;;
;;  * https://www.gnu.org/software/emacs/manual/html_node/emacs/Authentication.html
;;  * https://github.com/karthink/gptel#optional-securing-api-keys-with-authinfo
;;  * https://github.com/karthink/gptel#anthropic-claude
;;
(if (file-exists-p "~/.gnupg/secring.gpg")
    (use-package gptel
      :ensure t

      :bind
      ("C-c RET" . gptel-send)
      ("C-c C-m" . gptel-menu)

      ;; TODO: Fix issue with switching backends
      :config
      ;; Based on response from Claude Sonnet 4.6
      (defvar cmf/gptel-claude
        (gptel-make-anthropic "Claude"
          :stream t
          :key (gptel-api-key-from-auth-source "claude"))
        )
      
      ;; Set up ChatGPT key and use Claude as default backend
      (setq gptel-api-key (gptel-api-key-from-auth-source "chatgpt")
            gptel-backend cmf/gptel-claude)
      
      :custom
      (gptel-default-mode 'org-mode)
      (gptel-model 'claude-sonnet-5)
      (gptel-system "You are a helpful assistant.")
      )
  )

;; TODO: Consider removing this package as I do not use it
;;
;; This package can only be installed on Emacs >= 31.1 as it relies on
;; the compat-31.1 library.
(if (not (version< emacs-version "31.1"))
    (use-package mastodon
      :ensure t

      :hook ((mastodon-toot-mode . footnote-mode))

      :custom
      ;; DONT: Personal settings not appropriate for public!
      (mastodon-instance-url "https://mastodon.example.com")
      (mastodon-active-user "your-username-here")
      )
  )

(if (eq system-type 'darwin)
    (use-package osx-location
      :ensure t

      :hook
      (osx-location-changed .
                            (lambda ()
                              (setq calendar-latitude osx-location-latitude
                                    calendar-longitude osx-location-longitude
                                    calendar-location-name (format "%s, %s" osx-location-latitude osx-location-longitude)))
                            )

      :config
      (osx-location-watch)
      )
  )

(use-package multiple-cursors
  :ensure t

  :bind (
         ("C-S-c C-S-c" . mc/edit-lines)
         ("C->"         . mc/mark-next-like-this)
         ("C-<"         . mc/mark-previous-like-this)
         ("C-c C-<"     . mc/mark-all-like-this)
         )
  )

(use-package restclient
  :ensure t
  :mode ("\\.rtt\\'" . restclient-mode)

  :hook (restclient-mode . auto-fill-mode);
  )

(use-package sudo-edit
  :ensure t
  :no-require t

  :custom
  (sudo-edit-indicator-mode t)

  :config
  (custom-set-faces
   '(sudo-edit-header-face ((t (:background "firebrick" :foreground "white" :box (:line-width (2 . 2) :color "grey75" :style released-button))))))
   )

(unless (eq (executable-find "w3m") nil)
  (use-package w3m
    :ensure t
    :defer t
    )
  )


(provide 'cmf-enhancements)
;;; cmf-enhancements.el ends here
