;;; -*- lexical-binding: t -*-

;;; Package management and init file benchmark

(require 'package)
(require 'use-package)

(setopt package-archives
        '(("melpa" . "https://melpa.org/packages/")
          ("gnu-devel" . "https://elpa.gnu.org/devel/")
          ("nongnu-devel" . "https://elpa.nongnu.org/nongnu-devel/")))

(setopt package-selected-packages
        '(bash-completion
          benchmark-init
          bluetooth
          clipetty
          dts-mode
          easy-kill
          easy-kill-extras
          echo-bar
          ednc
          engine-mode
          enwc
          ghostel
          helm
          ibuffer-project
          kkp
          move-dup
          naysayer-theme
          no-littering
          pulseaudio-control
          rotate
          shell-command-x
          sly
          winum
          zenburn-theme))

(package-install-selected-packages t)

(setopt package-vc-selected-packages
        '((ecef :url "https://github.com/BooAA/ecef" :lisp-dir "lisp")
          (ewm :url "https://github.com/ezemtsov/ewm" :lisp-dir "lisp")
          (helm-rgfd :url "https://github.com/BooAA/helm-rgfd")))

(package-vc-install-selected-packages)

(setopt use-package-always-defer t
        use-package-compute-statistics t
        use-package-expand-minimally t)

;; (use-package benchmark-init
;;   :hook (after-init . benchmark-init/deactivate)
;;   :demand t)

(use-package no-littering :demand t)

;;; C source or configs that don't have feature to require

(use-package emacs
  :custom
  ;; C source
  (bidi-display-reordering 'left-to-right)
  (bidi-paragraph-direction 'left-to-right)
  (bidi-inhibit-bpa t)
  (completion-ignore-case t)
  (cursor-in-non-selected-windows nil)
  (delete-by-moving-to-trash t)
  (enable-recursive-minibuffers t)
  (fast-but-imprecise-scrolling t)
  (history-delete-duplicates t)
  (history-length t)
  (large-hscroll-threshold 1000)
  (long-line-threshold 1000)
  (mode-line-format '((vc-mode vc-mode) "  "
                      mode-line-buffer-identification "  "
                      mode-line-position "  "))
  (read-buffer-completion-ignore-case t)
  (redisplay-skip-fontification-on-input t)
  (ring-bell-function #'ignore)
  (scroll-preserve-screen-position t)
  (use-short-answers t)
  (user-full-name "BooAA")
  (visible-cursor nil)
  (window-combination-resize t)

  ;; startup.el
  (inhibit-startup-screen t)
  (user-mail-address "s930054123yaoyao@gmail.com")
  :bind
  ("M-R" . raise-sexp))

;;; Configuration for each package

(use-package apropos
  :bind ("C-h /" . apropos))

(use-package autorevert
  :custom
  (auto-revert-verbose nil)
  (global-auto-revert-non-file-buffers t)
  :hook
  (after-init . global-auto-revert-mode))

(use-package bash-completion
  :custom (bash-completion-use-separate-processes t)
  :hook (after-init . bash-completion-setup))

(use-package bluetooth)

(use-package browse-url
  :custom
  (browse-url-browser-function #'ecef-browse-url)
  :bind
  ("C-c z ." . browse-url-at-point)
  ("C-c z b" . browse-url-of-buffer)
  ("C-c z r" . browse-url-of-region)
  ("C-c z u" . browse-url)
  ("C-c z v" . browse-url-of-file))

(use-package cc-mode
  :custom
  (c-default-style
   '((c-mode . "linux")
     (c++-mode . "stroustrup")
     (java-mode . "java")
     (awk-mode . "awk")
     (other . "gnu"))))

(use-package clipetty
  :hook (after-init . global-clipetty-mode))

(use-package custom
  :init (setq custom--inhibit-theme-enable nil))

(use-package delsel
  :hook (after-init . delete-selection-mode))

(use-package dired
  :custom
  (dired-auto-revert-buffer t)
  (dired-dwim-target t)
  (dired-recursive-copies 'always)
  (dired-recursive-deletes 'always))

(use-package dts-mode)

(use-package easy-kill
  :bind ([remap kill-ring-save] . easy-kill))

(use-package easy-kill-extra)

(use-package ecef
  :custom
  (ecef-browse-url-force-new t)
  (ecef-permission-file (no-littering-expand-var-file-name "ecef-permissions"))
  (ecef-search-url "https://www.google.com/search?q=%s"))

(use-package echo-bar
  :custom
  (echo-bar-format
   '("[ "
     (:eval (format "%d" (1+ (tab-bar--current-tab-index))))
     " | "
     system-name
     " | "
     (:eval (format-time-string "%a %b %d | %H:%M"))
     " ]"))
  (echo-bar-minibuffer nil)
  (echo-bar-right-padding 1)
  (echo-bar-update-interval 3)
  :hook
  (after-init . echo-bar-mode))

(use-package ediff
  :custom
  (ediff-window-setup-function #'ediff-setup-windows-plain)
  (ediff-split-window-function #'split-window-horizontally))

(use-package ednc
  :init
  (defun ednc-top-notification ()
    (if-let* ((notification (car (ednc-notifications))))
        (ednc-format-notification notification)
      "")))

(use-package eglot
  :custom
  (eglot-autoshutdown t)
  (eglot-connect-timeout 15)
  (eglot-events-buffer-size 0)
  (eglot-extend-to-xref t)
  (eglot-ignored-server-capabilites
   '(:inlayHintProvider
     :documentFormattingProvider
     :documentRangeFormattingProvider
     :documentOnTypeFormattingProvider
     :semanticTokensProvider))
  (eglot-sync-connect nil))

(use-package eldoc
  :custom
  (eldoc-echo-area-display-truncation-message nil)
  (eldoc-echo-area-use-multiline-p nil))

(use-package elec-pair
  :custom (electric-pair-open-newline-between-pairs t)
  :hook (after-init . electric-pair-mode))

(use-package engine-mode
  :hook
  (after-init . engine-mode)
  :config
  (defengine google
    "https://www.google.com/search?ie=utf-8&oe=utf-8&q=%s"
    :keybinding "/")

  (defengine youtube
    "https://www.youtube.com/results?aq=f&oq=&search_query=%s"
    :keybinding "y"))

(use-package enwc
  :custom (enwc-default-backend 'nm))

(use-package ewm
  :init
  (defun ewm-run-command-async (command)
    (interactive (list (read-shell-command "$ ")))
    (start-process-shell-command command nil command))

  (defun ewm-screenshot ()
    (interactive)
    (let* ((dir (expand-file-name "~/Pictures/Screenshots/"))
           (file (concat dir (format-time-string "%Y-%m-%d_%H-%M-%S") ".png")))
      (make-directory dir t)
      (start-process-shell-command
       "grim-slurp" nil
       (format "grim -g \"$(slurp)\" %s" (shell-quote-argument file)))))
  :custom
  (ewm-cursor-size 16)
  (ewm-input-config
   '((keyboard :repeat-delay 190 :repeat-rate 75)
     (touchpad :tap t :natural-scroll t :accel-speed 0.5)))
  (ewm-output-config
   '(("Dell Inc. DELL U3223QE 9HSDF34" :width 3840 :height 2160 :scale 2)))
  (ewm-text-input-provider 'external)
  :bind
  (:map ewm-mode-map
        ("H-r" . ewm-run-command-async)
        ("H-<print>" . ewm-screenshot)
        ("H-<f1>" . pulseaudio-control-toggle-current-sink-mute)
        ("H-<f2>" . pulseaudio-control-decrease-sink-volume)
        ("H-<f3>" . pulseaudio-control-increase-sink-volume)
        ("H-S-<f1>" . pulseaudio-control-toggle-current-source-mute)
        ("H-S-<f2>" . pulseaudio-control-decrease-source-volume)
        ("H-S-<f3>" . pulseaudio-control-increase-source-volume)
        ("C-M-1" . ghostel-num)
        ("C-M-2" . ghostel-num)
        ("C-M-3" . ghostel-num)
        ("C-M-4" . ghostel-num)
        ("C-M-5" . ghostel-num)
        ("C-M-6" . ghostel-num)
        ("C-M-7" . ghostel-num)
        ("C-M-8" . ghostel-num)
        ("C-M-9" . ghostel-num)
        ("H-1" . tab-bar-select-tab)
        ("H-2" . tab-bar-select-tab)
        ("H-3" . tab-bar-select-tab)
        ("H-4" . tab-bar-select-tab)
        ("H-5" . tab-bar-select-tab)
        ("H-6" . tab-bar-select-tab)
        ("H-7" . tab-bar-select-tab)
        ("H-8" . tab-bar-select-tab)
        ("H-9" . tab-last)
        ("M-0" . winum-select-window-0)
        ("M-1" . winum-select-window-1)
        ("M-2" . winum-select-window-2)
        ("M-3" . winum-select-window-3)
        ("M-4" . winum-select-window-4)
        ("M-5" . winum-select-window-5)
        ("M-6" . winum-select-window-6)
        ("M-7" . winum-select-window-7)
        ("M-8" . winum-select-window-8)
        ("M-9" . winum-select-window-9)
        ("H-<left>" . windmove-left)
        ("H-<down>" . windmove-down)
        ("H-<up>" . windmove-up)
        ("H-<right>" . windmove-right)
        ("H-h" . windmove-left)
        ("H-j" . windmove-down)
        ("H-k" . windmove-up)
        ("H-l" . windmove-right)
        ("H-S-<left>" . windmove-swap-states-left)
        ("H-S-<down>" . windmove-swap-states-down)
        ("H-S-<up>" . windmove-swap-states-up)
        ("H-S-<right>" . windmove-swap-states-right)
        ("H-H" . windmove-swap-states-left)
        ("H-J" . windmove-swap-states-down)
        ("H-K" . windmove-swap-states-up)
        ("H-L" . windmove-swap-states-right)
        ("H-x <left>" . windmove-display-left)
        ("H-x <down>" . windmove-display-down) 
        ("H-x <up>" . windmove-display-up)
        ("H-x <right>" . windmove-display-right)
        ("H-x h" . windmove-display-left)
        ("H-x j" . windmove-display-down)
        ("H-x k" . windmove-display-up)
        ("H-x l" . windmove-display-right)
        ("H-x S-<left>" . windmove-delete-left)
        ("H-x S-<down>" . windmove-delete-down)
        ("H-x S-<up>" . windmove-delete-up)
        ("H-x S-<right>" . windmove-delete-right)
        ("H-x H" . windmove-delete-left)
        ("H-x J" . windmove-delete-down)
        ("H-x K" . windmove-delete-up)
        ("H-x L" . windmove-delete-right))
  :config
  (ednc-mode)
  (setopt echo-bar-format
          (append '((:eval (ednc-top-notification)) " ")
                  echo-bar-format)))

(use-package files
  :custom
  (auto-save-default nil)
  (confirm-kill-emacs nil)
  (confirm-kill-processes nil)
  (make-backup-files nil))

(use-package find-dired
  :bind (:map search-map ("f" . find-name-dired)))

(use-package flymake
  :custom
  (flymake-wrap-around t)
  :bind
  (:map flymake-mode-map
        ("s-n" . flymake-goto-next-error)
        ("s-p" . flymake-goto-prev-error)))

(use-package frame
  :custom (blink-cursor-mode nil)
  :bind ("C-z" . nil))

(use-package gdb-mi
  :custom
  (gdb-many-windows t)
  (gdb-restore-window-configuration-after-quit t))

(use-package ghostel
  :init
  (defun ghostel-num ()
    (interactive)
    (let ((num (- (event-basic-type last-command-event) ?0)))
      (when (and (>= num 1) (<= num 9))
        (ghostel num))))

  (defun ghostel-project-num ()
    (interactive)
    (let ((num (- (event-basic-type last-command-event) ?0)))
      (when (and (>= num 1) (<= num 9))
        (ghostel-project num))))
  :custom
  (ghostel-buffer-identification-format nil)
  (ghostel-buffer-name-function nil)
  (ghostel-project-buffer-scope 'identity)
  :bind
  ("C-M-1" . ghostel-num)
  ("C-M-2" . ghostel-num)
  ("C-M-3" . ghostel-num)
  ("C-M-4" . ghostel-num)
  ("C-M-5" . ghostel-num)
  ("C-M-6" . ghostel-num)
  ("C-M-7" . ghostel-num)
  ("C-M-8" . ghostel-num)
  ("C-M-9" . ghostel-num)
  (:map project-prefix-map
        ("1" . ghostel-project-num)
        ("2" . ghostel-project-num)
        ("3" . ghostel-project-num)
        ("4" . ghostel-project-num)
        ("5" . ghostel-project-num)
        ("6" . ghostel-project-num)
        ("7" . ghostel-project-num)
        ("8" . ghostel-project-num)
        ("9" . ghostel-project-num)))

(use-package grep
  :custom
  (grep-use-null-device nil)
  (grep-command "rg -n -H --no-heading --smart-case -e ")
  :bind
  (:map search-map ("g" . grep)))

(use-package helm
  :custom
  (helm-minibuffer-history-key nil)
  :bind
  (:map helm-map
        ("C-s" . nil)
        ("C-t" . nil)
        ("C-|" . helm-toggle-resplit-window))
  :defer 0.1)

(use-package helm-rgfd
  :bind (:map project-prefix-map ("/" . helm-rgfd)))

(use-package help
  :custom
  (help-window-select t)
  (help-window-keep-selected t))

(use-package hippie-exp
  :custom
  (hippie-expand-try-functions-list
   '(try-complete-file-name
     try-expand-dabbrev
     try-expand-dabbrev-all-buffers
     try-expand-dabbrev-from-kill
     try-expand-line
     try-expand-line-all-buffers
     try-expand-whole-kill
     try-complete-lisp-symbol
     try-expand-list
     try-expand-list-all-buffers))
  (hippie-expand-verbose nil)
  :bind
  ("M-/" . hippie-expand))

(use-package ibuffer
  :custom
  (ibuffer-default-sorting-mode 'major-mode)
  (ibuffer-show-empty-filter-groups nil)
  :bind
  ("C-x C-b" . ibuffer))

(use-package ibuffer-project
  :init
  (defun ibuffer-project-setup ()
    (setq ibuffer-filter-groups
          (ibuffer-project-generate-filter-groups))
    (unless (eq ibuffer-sorting-mode 'project-file-relative)
      (ibuffer-do-sort-by-project-file-relative)))
  :custom
  (ibuffer-project-use-cache t)
  (ibuffer-formats
   '((mark modified read-only locked " "
           (name 18 18 :left :elide)
           " "
           (size 9 -1 :right)
           " "
           (mode 16 16 :left :elide)
           " " project-file-relative)))
  :hook
  (ibuffer . ibuffer-project-setup))

(use-package isearch
  :custom
  (lazy-highlight-initial-delay 0.1)
  (isearch-lazy-count t)
  (isearch-resume-in-command-history t)
  (isearch-wrap-pause 'no)
  :bind
  ("C-s" . isearch-forward-regexp)
  ("C-r" . isearch-backward-regexp)
  (:map isearch-mode-map
        ("DEL" . isearch-del-char)
        ("C-M-d" . isearch-delete-char)
        ("C-g" . isearch-cancel)))

(use-package kkp
  :hook (after-init . global-kkp-mode))

(use-package mb-depth
  :hook (after-init . minibuffer-depth-indicate-mode))

(use-package midnight
  :hook (after-init . midnight-mode))

(use-package minibuffer
  :custom
  (completion-category-overrides '((eglot (styles basic flex))))
  (completions-max-height (round (* (frame-height) 0.3)))
  (read-file-name-completion-ignore-case t))

(use-package misc
  :bind ("C-<return>" . duplicate-line))

(use-package move-dup
  :bind
  ("M-<down>" . move-dup-move-lines-down)
  ("M-<up>" . move-dup-move-lines-up))

(use-package naysayer-theme
  :config (load-theme 'naysayer t))

(use-package novice
  :init (setq disabled-command-function nil))

(use-package ns-win
  :if (and (display-graphic-p) (eq system-type 'darwin))
  :custom
  (mac-command-modifier 'control)
  (mac-control-modifier 'super))

(use-package pixel-scroll
  :hook (after-init . pixel-scroll-precision-mode))

(use-package project
  :init
  (defun project-try-override (path)
    "Search for .project file as project root"
    (when-let* ((root (locate-dominating-file path ".project")))
      (cons 'transient (expand-file-name root))))
  :custom
  (project-compilation-buffer-name-function
   #'project-prefixed-buffer-name)
  :autoload
  (project-root)
  :config
  (add-to-list 'project-find-functions #'project-try-override))

(use-package pulseaudio-control
  :custom
  (pulseaudio-control-volume-step "2%")
  :hook
  (after-init . pulseaudio-control-default-sink-mode)
  (after-init . pulseaudio-control-default-source-mode))

(use-package repeat
  :hook (after-init . repeat-mode))

(use-package replace
  :bind ("C-%" . replace-regexp))

(use-package rotate
  :bind ("C-|" . rotate-layout))

(use-package savehist
  :hook (after-init . savehist-mode))

(use-package sendmail
  :custom (send-mail-function 'smtpmail-send-it))

(use-package shell-command-x
  :hook (after-init . shell-command-x-mode))

(use-package simple
  :custom
  (indent-tabs-mode nil)
  (backward-delete-char-untabify-method nil)
  (completion-show-help nil)
  (kill-region-dwim 'emacs-word)
  (kill-do-not-save-duplicates t)
  (save-interprogram-paste-before-kill t)
  (set-mark-command-repeat-pop t)
  :hook
  (after-init . line-number-mode)
  (after-init . column-number-mode))

(use-package sly
  :custom (inferior-lisp-program "sbcl"))

(use-package smtpmail
  :custom
  (smtpmail-smtp-server "smtp.gmail.com")
  (smtpmail-smtp-service 587))

(use-package so-long
  :hook (after-init . global-so-long-mode))

(use-package syntax
  :custom (syntax-wholeline-max 1000))

(use-package tab-bar
  :custom
  (tab-bar-close-button-show nil)
  (tab-bar-new-button nil)
  (tab-bar-new-tab-choice "*scratch*")
  (tab-bar-select-tab-modifiers '(super))
  (tab-bar-show nil)
  :hook
  (after-init . tab-bar-mode)
  (after-init . tab-bar-history-mode))

(use-package tramp
  :custom (tramp-use-connection-share nil))

(use-package uniquify
  :custom
  (uniquify-after-kill-buffer-p t)
  (uniquify-buffer-name-style 'forward)
  (uniquify-separator "/"))

(use-package vc-hooks
  :custom (vc-follow-symlinks t))

(use-package warning
  :custom (warning-minimum-level :error))

(use-package windmove
  :custom
  (windmove-default-keybindings '([ignore] super))
  (windmove-delete-default-keybindings '([?\s-x] shift))
  (windmove-display-default-keybindings '([?\s-x]))
  (windmove-swap-states-default-keybindings '([ignore] super shift))
  (windmove-wrap-around t)
  :bind
  (:map windmove-mode-map
        ("C-S-j" . windmove-down)
        ("C-S-k" . windmove-up)
        ("C-S-l" . windmove-right)
        ("C-S-h" . windmove-left)
        ;; Move
        ("s-h"   . windmove-left)
        ("s-j"   . windmove-down)
        ("s-k"   . windmove-up)
        ("s-l"   . windmove-right)
        ;; Swap
        ("s-H"   . windmove-swap-states-left)
        ("s-J"   . windmove-swap-states-down)
        ("s-K"   . windmove-swap-states-up)
        ("s-L"   . windmove-swap-states-right)
        ;; Display
        ("s-x h" . windmove-display-left)
        ("s-x j" . windmove-display-down)
        ("s-x k" . windmove-display-up)
        ("s-x l" . windmove-display-right)
        ;; Delete
        ("s-x H" . windmove-delete-left)
        ("s-x J" . windmove-delete-down)
        ("s-x K" . windmove-delete-up)
        ("s-x L" . windmove-delete-right))
  :hook
  (after-init . windmove-mode))

(use-package window
  :custom (switch-to-buffer-obey-display-actions t))

(use-package window-divider
  :custom
  (window-divider-default-bottom-width 4)
  (window-divider-default-right-width 4)
  :hook
  (after-init . window-divider-mode))

(use-package winum
  :custom
  (winum-mode-line-position 0)
  :bind
  (:map winum-keymap
        ("M-0" . winum-select-window-0)
        ("M-1" . winum-select-window-1)
        ("M-2" . winum-select-window-2)
        ("M-3" . winum-select-window-3)
        ("M-4" . winum-select-window-4)
        ("M-5" . winum-select-window-5)
        ("M-6" . winum-select-window-6)
        ("M-7" . winum-select-window-7)
        ("M-8" . winum-select-window-8)
        ("M-9" . winum-select-window-9))
  :hook
  (after-init . winum-mode))

(use-package xref
  :custom
  (xref-after-jump-hook '(xref-pulse-momentarily))
  (xref-search-program 'ripgrep)
  (xref-truncation-width 100))

(use-package zenburn-theme
  :demand t
  :config (load-theme 'zenburn t))

;;; Aliases

(defalias 'ev  'emacs-version)
(defalias 'eit 'emacs-init-time)

(defalias 'plp 'package-list-packages)
(defalias 'pi  'package-install)
(defalias 'pd  'package-delete)
(defalias 'pa  'package-autoremove)

(defalias 'cf 'copy-file)
(defalias 'df 'delete-file)
(defalias 'rf 'rename-file)

(defalias 'lt 'load-theme)
(defalias 'dt 'disable-theme)

(defalias 'rd 'redraw-display)
(defalias 'sb 'scratch-buffer)

(provide 'init)
