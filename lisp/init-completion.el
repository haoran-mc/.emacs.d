;;; init-completion.el ---                                  -*- lexical-binding: t; -*-

;; Copyright (C) 2024  Haoran Liu

;; Author: Haoran Liu <haoran.mc@outlook.com>
;; Keywords:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;

;;; Code:

;; completion ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(setq completion-ignore-case t)


;; corfu ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'corfu) ;; 补全
(require 'corfu-popupinfo)
(setq corfu-auto t        ;; enable auto completion
      corfu-auto-prefix 1 ;; minimum length of prefix for completion
      corfu-auto-delay 0
      corfu-scroll-margin 0
      corfu-on-exact-match nil ;; 即使只有一个 candidate 也不自动选中
      corfu-popupinfo-delay 10)
;; `corfu-auto-commands' 删除了默认配置里的两个删除命令：在退格键时不触发补全命令
(setq corfu-auto-commands '("self-insert-command\\'" c-electric-colon c-electric-lt-gt c-electric-slash c-scope-operator))

(dolist (mode-hook '(emacs-lisp-mode-hook
                     python-mode-hook
                     go-mode-hook
                     rust-mode-hook
                     js-mode-hook
                     typescript-mode-hook))
  (add-hook mode-hook #'corfu-mode))

(with-eval-after-load 'yasnippet
  (define-key corfu-map (kbd "<tab>") #'yas-expand))

(define-key corfu-map (kbd "SPC") nil)
(define-key corfu-map (kbd "RET") 'corfu-complete)
(define-key corfu-map (kbd "M-<") 'corfu-first)
(define-key corfu-map (kbd "M->") 'corfu-last)
(define-key corfu-map (kbd "C-d") 'corfu-scroll-up)
(define-key corfu-map (kbd "C-u") 'corfu-scroll-down)
(define-key corfu-map (kbd "C-h") 'corfu-info-documentation)

(require 'corfu-history)
(corfu-history-mode)
(add-to-list 'savehist-additional-variables 'corfu-history)            ;; savehist 记忆补全频率
(add-to-list 'savehist-additional-variables 'extended-command-history) ;; savehist 记忆 M-x 历史命令频率


;; flymake ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; eglot 默认会自动启用 flymake，不需要额外增加 hook
(add-hook 'emacs-lisp-mode-hook #'(lambda () (flymake-mode -1)))

;; 在行尾显示诊断消息（Emacs 30 开始支持）, 'short 只显示一条最重要信息，t 显示所有信息。
(setq flymake-show-diagnostics-at-end-of-line 'short)

(with-eval-after-load 'flymake
  (keymap-set flymake-mode-map "M-P" #'flymake-goto-prev-error)
  (keymap-set flymake-mode-map "M-N" #'flymake-goto-next-error))

(add-hook 'flymake-mode-hook
          (lambda ()
            (add-hook 'eldoc-documentation-functions 'flymake-eldoc-function nil t)))


;; xref ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(setq xref-history-storage 'xref-window-local-history) ;; 各窗口独立维护跳转历史
(with-eval-after-load 'xref
  (add-hook 'xref-after-return-hook #'recenter)) ;; 跳转返回后居中


;; eglot ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '((python-mode python-ts-mode) "basedpyright-langserver" "--stdio"))
  (define-key eglot-mode-map (kbd "C-c c a") 'eglot-code-actions)
  (define-key eglot-mode-map (kbd "C-c c i") 'eglot-find-implementation)
  (define-key eglot-mode-map (kbd "C-c c r") 'eglot-rename)
  (define-key eglot-mode-map (kbd "M-.") 'xref-find-definitions)
  (define-key eglot-mode-map (kbd "M-,") 'xref-pop-marker-stack)
  (define-key eglot-mode-map (kbd "M-?") 'xref-find-references))

(dolist (mode-hook '(python-mode-hook ;; emacs 内置 flymake-elisp、eldoc、xref 对 elisp 的支持是原生的，比套一层 LSP 协议更快更直接，不需要在 emacs-lisp-mode 开启 eglot
                     go-mode-hook
                     c-mode-hook
                     c++-mode-hook
                     rust-mode-hook
                     js-mode-hook
                     typescript-mode-hook))
  (add-hook mode-hook #'eglot-ensure))

(setq eglot-ignored-server-capabilities '(:hoverProvider             ;; 光标位置信息
                                          :documentHighlightProvider ;; 高亮当前 symbol
                                          :inlayHintProvider)        ;; 显示 inlay hint 提示
      eglot-extend-to-xref t            ;; xref 打开的项目外源码复用来源项目的服务器，避免为依赖另启服务器，加快代码文件打开时间
      eglot-code-action-indications nil ;; 关闭后台的自动 code action，手动通过 C-c c a 触发
      eglot-sync-connect nil            ;; 后台连接语言服务器，不阻塞编辑
      eglot-autoshutdown t              ;; 当最后一个源码 buffer 关闭时自动关闭 eglot server
      eglot--mode-line-format nil)

(setq-default eglot-workspace-configuration
              '( :gopls ( :usePlaceholders t
                          :staticcheck t)
                 :pyright ( :openFilesOnly t
                            :typeCheckingMode "basic")
                 :basedpyright.analysis ( :diagnosticMode "openFilesOnly" ;; 仅诊断打开的文件
                                          :typeCheckingMode "basic")))    ;; 基础类型检查

(provide 'init-completion)
;;; init-completion.el ends here
