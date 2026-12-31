;;; init-os.el --- Platform settings -*- lexical-binding: t -*-

;; Copyright (C) 2023  Haoran Liu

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
;; 1. [X] change CapsLock -> Control
;;
;; 2.
;; +----------+----------+-----------+
;; | control  | option   | command   |
;; +----------+----------+-----------+
;;     ↓
;; +----------+----------+-----------+
;; | control  | super    | meta      |
;; +----------+----------+-----------+

;;; Code:

;; macOS
(when ran--os-mac
  ;; Useful when use an external keyboard
  (defun my/osx-swap-option-and-command ()
    "Swap `mac-option-modifier' and `mac-command-modifier'."
    (interactive)
    (cl-rotatef mac-option-modifier mac-command-modifier)
    (message "mac-option-modifier: %s, mac-command-modifier: %s" mac-option-modifier mac-command-modifier))

  ;; Frame ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  (modify-frame-parameters nil '((fullscreen . maximized))) ;; fullboth → maximized macos 固定emacs窗口位置

  (add-to-list 'default-frame-alist '(ns-appearance . dark))          ;; 深色外观
  (add-to-list 'default-frame-alist '(ns-transparent-titlebar . nil)) ;; 透明标题栏

  (setq mac-option-modifier 'super ;; Option 映射为 Super
        mac-command-modifier 'meta ;; Command 映射为 Meta

        ns-pop-up-frames nil) ;; 不在新 frame 打开文件（如 Finder 的 "Open with Emacs")

  ;; disable ⌘-h https://emacs.stackexchange.com/a/14825/39425
  (setq mac-pass-command-to-system nil))

;; Linux
(when ran--os-linux
  (setq x-gtk-use-system-tooltips nil
        x-gtk-use-native-input t
        x-underline-at-descent-line t))


;; Emacs
;;  └─ init-os.el
;;      └─ exec-path-from-shell-initialize
;;          └─ zsh -lc (非交互式登录 shell)
;;              ├─ .zshenv（不存在）
;;              ├─ .zprofile
;;              │   ├─ Homebrew
;;              │   ├─ OrbStack
;;              │   ├─ Toolbox
;;              │   └─ env.zsh
;;              └─ .zlogin（不存在）
(require 'cache-path-from-shell)
(when ran--os-mac
  (setq exec-path-from-shell-arguments '("-l"))) ;; 跳过 .zshrc 中的交互式插件

(dolist (var '("LANG" "LC_CTYPE"))
  (add-to-list 'exec-path-from-shell-variables var))

(exec-path-from-shell-initialize)

(provide 'init-os)
;;; init-os.el ends here
