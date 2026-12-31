;;; init-base.el --- The necessary settings -*- lexical-binding: t -*-

;; Copyright (C) 2022  Haoran Liu

;; Author: HaoRan Liu <haoran.mc@outlook.com>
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
(setq user-full-name "Haoran Liu")

(setq inhibit-x-resources t          ;; 不使用 X 资源文件
      inhibit-default-init t         ;; 不加载系统默认的 default.el
      inhibit-startup-screen t       ;; 不显示启动屏幕
      inhibit-startup-buffer-menu t) ;; 不显示启动时的缓冲区菜单

(setq package-archives ;; 使用国内镜像源
      '(("gnu"   . "http://elpa.emacs-china.org/gnu/")
        ("melpa" . "http://elpa.emacs-china.org/melpa/")))

(add-hook 'after-init-hook 'server-mode) ;; 允许 emacsclient 连接
(setq confirm-kill-processes nil)        ;; 退出自动杀掉进程


;; Encoding ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(setq-default default-enable-multibyte-characters t) ;; 启用多字节字符集支持，允许使用和显示各种字符，包括中文、日文、韩文等
(prefer-coding-system 'utf-8)
(set-language-environment "English") ;; 也可以设为 English，逻辑上使用 UTF-8
(set-default-coding-systems 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
(setq default-buffer-file-coding-system 'utf-8)

;; Use TeX as default IM
;; (setq default-input-method "TeX")


;; Frame ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(menu-bar-mode -1)
(tool-bar-mode -1)
(scroll-bar-mode -1)
(tooltip-mode -1)                   ;; 不显示任何 tooltips
(setq use-file-dialog nil           ;; 不使用系统对话框，系统风格不同
      use-dialog-box nil)

(setq frame-title-format            ;; absolute path of the current file
      '(:eval (if (buffer-file-name)
                  (abbreviate-file-name (buffer-file-name))
                "%b")))

(setq frame-resize-pixelwise t      ;; Pixelwise resize 像素级缩放，保证 mac 平台最大化窗口时无空隙
      window-resize-pixelwise t)


;; Scrolling ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(setq scroll-conservatively 101     ;; 控制滚动时的行为，如果设置为一个较大的值（例如 101），则 Emacs 会尽量保持在窗口中显示的内容不变，而不是让光标移动到窗口中央。这有助于使滚动更加平滑。
      ;; scroll-step 2
      ;; hscroll-step 2
      scroll-margin 2               ;; 滚动边缘的行数
      hscroll-margin 2              ;; 水平滚动边缘的列数
      scroll-preserve-screen-position 'always ;; 尽量保持屏幕上的内容不变，即使光标在窗口的边缘
      auto-window-vscroll nil)      ;; 禁用自动垂直滚动的功能

(setq isearch-allow-scroll t)       ;; isearch 搜索时可以滚动屏幕


;; Display ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(fringe-mode '(6 . 6))              ;; 设置Fringe的宽度，左右各设置6个像素

;; 设置Fringe的显示方式
(setq-default left-fringe-width 6)  ;; 设置左侧Fringe的宽度为6个像素
(setq-default right-fringe-width 6) ;; 设置右侧Fringe的宽度为6个像素

(setq display-raw-bytes-as-hex t)   ;; 将无法正常解码的原始字节以十六进制显示，例如 \200 显示为 \x80，方便查看乱码和二进制数据
(setq what-cursor-show-names t)     ;; C-x = 显示字符名称

(blink-cursor-mode 0)               ;; 指针闪动，帮助我快速定位光标位置
(setq blink-cursor-blinks 100)      ;; 闪动 100 次
(setq x-stretch-cursor t)           ;; 光标在 TAB 字符上会显示为一个大方块
(setq-default cursor-in-non-selected-windows t) ;; 分屏时，未选中的窗格也显示光标

(add-hook 'find-file-hook (lambda () (hl-line-mode 1))) ;; 高亮当前行
(setq help-window-select t)


;; Files ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(auto-compression-mode 1)           ;; 打开压缩文件时自动解压缩
(setq tramp-default-method "ssh")   ;; 设置传送文件默认的方法

;; Enable the disabled dired commands
(put 'dired-find-alternate-file 'disabled nil)

;; 自动更新 buffer
(require 'autorevert)
(setq auto-revert-verbose t)
(global-auto-revert-mode 1)

(defun file-to-string (file)
  "File to string function"
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(setq initial-scratch-message
      (file-to-string
       (locate-user-emacs-file "resources/initial-scratch-message.txt")))


;; Editing ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(setq-default fill-column 80)

(setq default-major-mode 'text-mode) ;; 设置默认的主模式为 TEXT 模式

(delete-selection-mode 1)            ;; Delete selected part when type
(transient-mark-mode 1)              ;; 标记高亮
(setq delete-pair-blink-delay 0)     ;; No visual feedback when deleting a pair.
(setq read-quoted-char-radix 16)     ;; 设置 引用字符 的基数

(add-hook 'after-change-major-mode-hook
          (lambda ()
            (modify-syntax-entry ?_ "w")     ;; 下划线全局按单词字符处理
            (when (derived-mode-p 'text-mode ;; 连字符在文本、elisp模式中按单词字符处理
                                  'emacs-lisp-mode)
              (set-syntax-table (copy-syntax-table (syntax-table)))
              (modify-syntax-entry ?- "w"))))

;; Enable upcase and downcase region
(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)

;; Enable the disabled narrow commands
(put 'narrow-to-defun  'disabled nil)
(put 'narrow-to-page   'disabled nil)
(put 'narrow-to-region 'disabled nil)

(add-hook 'imenu-after-jump-hook 'recenter)

(setq-default comment-style 'indent) ;; 设定自动缩进的注释风格

(defun comment-or-uncomment ()
  "Comment or uncomment the current line or region.

If the region is active and `transient-mark-mode' is on, call
`comment-or-uncomment-region'.
Else, if the current line is empty, insert a comment and indent
it.
Else, call `comment-or-uncomment-region' on the current line."
  (interactive)
  (if (region-active-p)
      (comment-or-uncomment-region (region-beginning) (region-end))
    (if (save-excursion
          (beginning-of-line)
          (looking-at "\\s-*$"))
        (comment-dwim nil)
      (comment-or-uncomment-region (line-beginning-position) (line-end-position)))))

(global-set-key [remap comment-dwim] 'comment-or-uncomment)


;; Kill Ring and Clipboard ;;;;;;;;;;;;;;;;;;;;;;
(setq kill-ring-max 1024)              ;; 用一个很大的 kill ring. 防止不小心删掉重要的东西
(setq mark-ring-max 1024)              ;; 设置的 mark ring 容量
(setq global-mark-ring-max 1024)       ;; 设置最大的全局标记容量

(setq select-enable-clipboard t)       ;; Cutting and pasting use clipboard
(setq copy-region-blink-delay 0        ;; 复制时不闪动光标
      save-interprogram-paste-before-kill t ;; 将系统剪贴板内容保存到 kill-ring，可以使用 M-y 找回
      kill-do-not-save-duplicates t    ;; 避免连续保存重复的复制内容
      kill-whole-line t)               ;; 行首 C-k 连同换行符一起剪切


;; History and Bookmarks ;;;;;;;;;;;;;;;;;;;;;;;;
(setq bookmark-default-file ran--bookmark-file
      bookmark-save-flag 1) ;; 书签变更后立即保存

;; 读取默认书签时跳过 Git 检查和 .el 文件的模式匹配
(define-advice bookmark-maybe-load-default-file (:around (orig) my/fast-bookmark-load)
  (let (vc-handled-backends auto-mode-alist)
    (funcall orig)))

;; Back to the previous position
(add-hook 'after-init-hook 'save-place-mode)

(add-hook 'after-init-hook 'recentf-mode)
(setq recentf-max-saved-items 600
      recentf-auto-cleanup 'mode ;; 启用时清理失效记录
      recentf-exclude '(;; Folders on MacOS start
                        "^/private/tmp/"
                        "^/var/folders/"
                        ;; Folders on MacOS end
                        "^/tmp/"
                        "/ssh\\(x\\)?:"
                        "/su\\(do\\)?:"
                        "^/usr/include/"
                        "/TAGS\\'"
                        "COMMIT_EDITMSG\\'"))


;; Messages and Warnings ;;;;;;;;;;;;;;;;;;;;;;;;
(setq message-log-max t)               ;; 设置 message 记录全部消息, 而不用截去
(setq ring-bell-function 'ignore)      ;; 完全禁用响铃
(setq warning-minimum-level :error)    ;; 提高告警级别

(defun my/suppress-package-cl-deprecated-warning (fn type message &rest args)
  "Suppress the legacy `cl' package deprecation warning."
  (unless (string-match-p "\\`Package cl is deprecated\\'" message)
    (apply fn type message args)))

;; Keep Emacs' original load handling and suppress only this one noisy warning.
(advice-add 'display-warning :around #'my/suppress-package-cl-deprecated-warning)


;; Emacs Lisp ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(setq max-lisp-eval-depth 40000)       ;; lisp 最大执行深度
(setq max-specpdl-size 10000)          ;; 最大容量

(setq eval-expression-print-length nil) ;; 设置执行表达式的长度没有限制
(setq eval-expression-print-level nil)  ;; 设置执行表达式的深度没有限制
(setq print-escape-newlines t)          ;; 显示字符窗中的换行符为 \n

;; Enable the disabled `list-timers', `list-threads' commands
(put 'list-timers 'disabled nil)
(put 'list-threads 'disabled nil)


(provide 'init-base)
;;; init-base.el ends here
