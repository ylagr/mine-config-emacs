; init-package.el --- Initialization package file for Emacs  -*- lexical-binding: t; -*-
;;; Commentary:
;;; Emacs Startup File --- initialization for Emacs
;;; code:

(use-package vertico
  :ensure t
  :init
  (vertico-mode)
  (vertico-flat-mode)
  (vertico-multiform-mode)
  (icomplete-mode -1)
  )

(use-package meow
  :ensure t
  :config
  ;; 1. 注册纯净的 passthrough 状态（完全空的 keymap，按键 100% 穿透到 Major Mode 和 Global）
  (defvar l:meow-passthrough-state-keymap (make-sparse-keymap))

  (meow-define-state passthrough
    "Native Emacs passthrough state without any key intercept."
    :lighter " [E]"
    :keymap l:meow-passthrough-state-keymap)

  ;; 兼容别名
  (defalias 'l:meow-passthrough-mode #'meow-passthrough-mode)
  (defalias 'l:meow-passthrough-mode-p #'meow-passthrough-mode-p)

  ;; 2. 绑定从 passthrough 回到 normal 模式的退回按键（通常保留 ESC）
  (meow-define-keys 'passthrough
    '("<escape>" . meow-normal-mode))

  ;; 3. 将原本进入 insert 模式的命令与状态重定向到 passthrough
  ;; 这样你在 normal 模式按 i, a, c, s, o 等任何会进 insert 的键，都会自动进入 passthrough
  (defun l:func:meow--redirect-insert-to-passthrough (orig-fun state &rest args)
    "Redirect \\='insert state to \\='passthrough state."
    (if (eq state 'insert)
        (apply orig-fun 'passthrough args)
      (apply orig-fun state args)))
  (advice-add 'meow--switch-state :around #'l:func:meow--redirect-insert-to-passthrough)
  ;; (defalias 'meow-insert #'meow-passthrough-mode)

  ;; 4. 配置 major-mode 默认状态表，彻底移除 insert，换成 passthrough（注：值必须为 state 符号）
  (setq meow-mode-state-list
	'((prog-mode . passthrough)
          (text-mode . passthrough)
          (conf-mode . passthrough)
          (fundamental-mode . passthrough)
          (special-mode . passthrough)
          (dired-mode . passthrough)
          (wdired-mode . passthrough)
          (compilation-mode . passthrough)
          (comint-mode . passthrough)
          (eshell-mode . passthrough)
          (term-mode . passthrough)
          (eat-mode . passthrough)
          (Custom-mode . passthrough)
          (diff-mode . passthrough)
          (calendar-mode . passthrough)
          (calc-mode . passthrough)))

  ;; 5. 设置光标样式（保持与 insert 一样的竖线光标）
  (setq meow-cursor-type-passthrough '(bar . 3))
  (setq meow-cheatsheet-layout meow-cheatsheet-layout-qwerty)
  (meow-motion-define-key '("<escape>" . ignore))
  (meow-leader-define-key '("/" . meow-keypad-describe-key)
			  '("?" . meow-cheatsheet))
  (meow-normal-define-key '("i" . meow-insert)
			  '("/" . meow-search-highlight)
			  '("C" . meow-quit)
			  '("<escape>" . ignore)
			  '("|" . meow-goto-line)
			  '("\\" . meow-line)
			  '("a" . meow-append)
			  '("-" . negative-argument)
			  '(";" . meow-reverse)
			  '("," . meow-inner-of-thing)
			  '("." . meow-bounds-of-thing)
			  '("[" . meow-beginning-of-thing)
			  '("]" . meow-end-of-thing)
			  '("A" . meow-open-below)
			  '("I" . meow-open-above)
			  '("s" . backward-char)
			  '("d" . next-line)
			  '("f" . forward-char)
			  '("e" . previous-line)
			  '("o" . meow-block)
			  '("O" . meow-to-block)
			  '(":" . execute-extended-command))
  ;; 6. 切换窗口/Tab/Buffer 时自动安全切换到 passthrough
  (defvar l:meow--last-selected-window nil)
  (defvar l:meow--last-selected-buffer nil)

  (defun l:func:meow-switch-to-passthrough-safe (&optional buffer)
    "Switch BUFFER or current buffer to passthrough when editable."
    (let ((buf (or buffer (current-buffer))))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (and (bound-and-true-p meow-global-mode)
                     (not (minibufferp))
                     (or (bound-and-true-p meow-mode)
                         ;; fundamental-mode buffers created by get-buffer-create may skip
                         ;; after-change-major-mode-hook, leaving meow-mode nil with default normal-mode t.
                         (bound-and-true-p meow-normal-mode)))
            (unless (bound-and-true-p meow-mode)
              (meow-mode 1))
            (when (and (bound-and-true-p meow-mode)
                       (not buffer-read-only)
                       (not (derived-mode-p 'special-mode 'dired-mode
                                            'compilation-mode 'Custom-mode
                                            'diff-mode))
                       (not (meow-passthrough-mode-p)))
              (meow--switch-state 'passthrough)))))))

  (defun l:func:meow--on-window-or-buffer-change (&optional frame)
    "Switch to passthrough when the selected window or its buffer changes."
    (let ((target-frame (or frame (selected-frame))))
      (when (and (frame-live-p target-frame)
                 (eq target-frame (selected-frame))
                 (not (frame-parent target-frame)))
        (let ((win (frame-selected-window target-frame)))
          (when (and (window-live-p win)
                     (not (window-minibuffer-p win)))
            (let ((buf (window-buffer win)))
              (unless (and (eq win l:meow--last-selected-window)
                           (eq buf l:meow--last-selected-buffer))
                (setq l:meow--last-selected-window win
                      l:meow--last-selected-buffer buf)
                (l:func:meow-switch-to-passthrough-safe buf))))))))

  (defun l:func:meow--on-tab-bar-select (&rest _args)
    "Switch selected window buffer to passthrough after switching tab-bar tabs."
    (let ((win (selected-window)))
      (when (and (window-live-p win)
                 (not (window-minibuffer-p win)))
        (let ((buf (window-buffer win)))
          (setq l:meow--last-selected-window win
                l:meow--last-selected-buffer buf)
          (l:func:meow-switch-to-passthrough-safe buf)))))

  (defun l:func:tab-line-select-tab-advice (&optional event)
    "Switch clicked tab-line tab buffer to passthrough, even in unselected windows."
    (when-let* ((posnp (and event
                            (fboundp 'tab-line-event-start)
                            (ignore-errors (tab-line-event-start event))))
                (win (posn-window posnp)))
      (when (window-live-p win)
        (let ((buf (window-buffer win)))
          (when (eq win (selected-window))
            (setq l:meow--last-selected-window win
                  l:meow--last-selected-buffer buf))
          (l:func:meow-switch-to-passthrough-safe buf)))))

  (add-hook 'window-selection-change-functions #'l:func:meow--on-window-or-buffer-change)
  (add-hook 'window-buffer-change-functions #'l:func:meow--on-window-or-buffer-change)
  (add-hook 'tab-bar-tab-post-select-functions #'l:func:meow--on-tab-bar-select)
  (with-eval-after-load 'tab-line
    (advice-add 'tab-line-select-tab :after #'l:func:tab-line-select-tab-advice))

  ;; 7. 修正 meow-shims 与输入法对 passthrough 状态的兼容
  (defun l:func:meow--switch-to-normal-advice (orig-fun &rest args)
    "Prefer passthrough over normal when returning from shimmed modes."
    (if (or (derived-mode-p 'wdired-mode)
            (bound-and-true-p wgrep-prepared)
            (bound-and-true-p grep-edit-mode)
            (eq (meow--mode-get-state) 'passthrough))
        (meow--switch-state 'passthrough)
      (apply orig-fun args)))
  (advice-add 'meow--switch-to-normal :around #'l:func:meow--switch-to-normal-advice)

  (defun l:func:meow--switch-to-motion-advice (orig-fun &rest args)
    "Return to passthrough instead of motion after editing in dired/grep."
    (if (and (derived-mode-p 'dired-mode 'grep-mode)
             (eq (meow--mode-get-state) 'passthrough))
        (meow--switch-state 'passthrough)
      (apply orig-fun args)))
  (advice-add 'meow--switch-to-motion :around #'l:func:meow--switch-to-motion-advice)

  (defun l:func:meow--input-method-advice (fnc key)
    "Allow built-in quail input methods in passthrough state as well as insert state."
    (funcall (if (and (boundp 'meow-mode) meow-mode
                      (not (or (meow-insert-mode-p)
                               (meow-passthrough-mode-p))))
                 #'list
               fnc)
             key))
  (advice-add 'meow--input-method-advice :override #'l:func:meow--input-method-advice)

  ;; 8. 兼容 lsp-bridge 补全检查：允许在 passthrough 状态下弹出补全
  (with-eval-after-load 'lsp-bridge
    (defun l:func:lsp-bridge--is-meow-state-advice (orig-fun &rest args)
      (or (apply orig-fun args)
          (bound-and-true-p meow-passthrough-mode)))
    (advice-add 'lsp-bridge--is-meow-state :around #'l:func:lsp-bridge--is-meow-state-advice))

  ;; 在所有状态、mode-state-list、advice 与 hook 配置就绪后再全局启用 meow
  (meow-global-mode 1)
  (l:func:meow--on-window-or-buffer-change (selected-frame))

  :init
  (defun l:func:meow-append ()
    (interactive)
    (let ((use-region (use-region-p)))
      (meow-append)
      (unless use-region
	(forward-char)))))


(provide 'init-package)
