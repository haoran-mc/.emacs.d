;;; init-evil.el --- vim model editing               -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Haoran Liu

;; Author: Haoran Liu <haoran.mc@foxmail.com>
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
(require 'init-macros)

(setq evil-disable-insert-state-bindings t                  ;; 插入状态使用大部分 Emacs 原生按键

      ;; window behavior
      evil-split-window-below t
      evil-vsplit-window-right t

      ;; ex / search behavior
      evil-ex-complete-emacs-commands nil                   ;; 在 ex 命令行按 TAB 不补全 emacs 命令
      evil-ex-interactive-search-highlight 'selected-window ;; 输入搜索内容时，只在当前窗格高亮匹配项

      ;; motion / editing behavior
      evil-respect-visual-line-mode t                       ;; 开启 visual-line-mode 时，上下移动按屏幕上的折行计算
      evil-want-integration t                               ;; 加载 evil 与其他 emacs 功能的集成代码
      evil-want-keybinding nil                              ;; 跳过 evil 为其他主模式提供的默认按键和初始状态
      evil-want-fine-undo t                                 ;; 按 emacs 的规则分步撤销插入状态中的编辑
      evil-want-C-g-bindings t                              ;; 用 g C-g 统计字数
      evil-want-C-u-scroll t                                ;; 用 C-u 向上滚动，默认滚半屏
      evil-symbol-word-search t)                            ;; 用 * 和 # 向前或向后搜索光标处的整个符号

;; before ↑
(require 'evil)

(dolist (mode '(eshell-mode term-mode vterm-mode ;; term mode
                            magit-mode magit-popup-mode vc-annotate-mode ;; git
                            magit-blame-mode
                            dired-mode dirvish-mode treemacs-mode ;; dired mode
                            org-agenda-mode xref--xref-buffer-mode ;; org mode
                            fanyi-mode
                            Info-mode))
  (evil-set-initial-state mode 'emacs))

;; Magit blame 是在已经打开的文件里开启一个 minor mode。单独登记规则，Evil 当下仍会停在 normal，所以需要 minor-mode 加一个 hook
(add-hook 'magit-blame-mode-hook (lambda () (when evil-local-mode (evil-initialize-state))))

(evil-mode 1)
(setq evil-insert-state-cursor 'bar)

;; Silence line out of range error.
(shut-up! #'evil-indent)

;; normal/visual state
(dolist (map '(evil-normal-state-map
               evil-visual-state-map
               evil-motion-state-map))
  (dolist (key '("TAB"
                 "M-x" "M-w" "M-q" "M-/" "M-." "M-,"
                 "C-k" "C-."))
    (define-key (symbol-value map) (kbd key) nil)))

;; (define-key evil-ex-map "q" #'kill-this-buffer)
(with-eval-after-load 'consult
  (define-key evil-normal-state-map (kbd "/") #'consult-line))

(with-eval-after-load 'org
  (evil-define-key 'normal org-mode-map (kbd "/") #'consult-line))

(provide 'init-evil)
;;; init-evil.el ends here
