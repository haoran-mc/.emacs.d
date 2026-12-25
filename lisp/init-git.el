;;; init-git.el --- Git is awesome -*- lexical-binding: t -*-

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
;;

;; The awesome git client
;;
;; Explicit binding makes it load lazily although it's the default.
;; See `magit-define-global-key-bindings' for more information.
;; magit ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(setq magit-diff-refine-hunk t            ;; 选中差异块时，按单词高亮行内差异
      magit-diff-paint-whitespace nil     ;; 不额外高亮空白字符
      magit-ediff-dwim-show-on-hunks t    ;; 在差异块上用 Ediff 查看已暂存或未暂存的改动
      magit-log-arguments '("-n256" "--graph" "--decorate" "--color")
      magit-display-buffer-function 'magit-display-buffer-same-window-except-diff-v1) ;; 在当前窗口打开 Magit，差异和进程输出另开窗口

;; similar to vc-annotate, vc-region-history
(setq magit-blame-styles
      '((margin                                  ;; 在左侧边栏显示每行的提交信息
         (margin-width . 32)                     ;; 边栏宽度为 32 列
         (margin-format . ("%A %a %f"))          ;; 显示作者时间和作者名，末尾用空格补齐
         (margin-face . magit-blame-margin)      ;; 边栏使用默认的 blame 样式
         (margin-body-face . magit-blame-dimmed) ;; 同一提交块内，淡化首行以外的标注
         (show-message . t))))                   ;; 移到另一个提交块时，在回显区显示提交摘要


;; vc ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'vc) ;; BUILT-IN 内置的版本控制工具，`diff-hl' 依赖 `vc'
(setq vc-follow-symlinks t        ;; 通过软链接打开受版本控制的文件时，直接访问源文件
      vc-allow-async-revert t     ;; 还原文件时，允许在差异显示完之前确认还原
      vc-handled-backends '(Git)) ;; 只用 vc 管理 git 仓库


;; diff-hl ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Highlight uncommitted changes using VC
(require 'diff-hl) ;; 在窗口边缘高亮改动行
(add-hook 'magit-pre-refresh-hook 'diff-hl-magit-pre-refresh)   ;; diff-hl 1.11.0 起已弃用，调用无效果
(add-hook 'magit-post-refresh-hook 'diff-hl-magit-post-refresh) ;; Magit 刷新后，更新文件的改动标记
(add-hook 'prog-mode-hook 'diff-hl-mode)

(require 'diff-hl-dired) ;; 在 Dired 中标出有改动的文件
(add-hook 'dired-mode-hook 'diff-hl-dired-mode-unless-remote) ;; 只在浏览本地目录时启用

(defun my/diff-hl-find-hunk ()
  "Go to the next hunk, loop to the beginning of the file."
  (interactive)
  (let ((next-hunk (diff-hl-search-next-hunk))
        (prev-hunk (diff-hl-search-next-hunk t)))
    (cond (next-hunk (goto-char (overlay-start next-hunk))) ;; 跳到下一处改动的开头
          (prev-hunk (progn                                 ;; 只剩前面有改动时，从文件开头重新找
                       (goto-line 1)
                       (goto-char (overlay-start (diff-hl-search-next-hunk)))))
          (t (message "No further hunks found")))))


;; smerge ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defface my/smerge-upper-marker '((t (:foreground "#553333" :background "#ffdddd" :extend t))) "上方版本标记。")
(defface my/smerge-base-marker  '((t (:foreground "#555522" :background "#ffffcc" :extend t))) "共同祖先标记。")
(defface my/smerge-lower-marker '((t (:foreground "#335533" :background "#ddffdd" :extend t))) "下方版本标记。")

(defun my/smerge-highlight-markers ()
  (let ((keywords `((,smerge-begin-re (0 'my/smerge-upper-marker t))
                    (,smerge-base-re  (0 'my/smerge-base-marker t))
                    (,smerge-lower-re (0 'my/smerge-lower-marker t))
                    (,smerge-end-re   (0 'my/smerge-lower-marker t)))))
    (if smerge-mode
        (font-lock-add-keywords nil keywords 'append) ;; 让冲突标记整行覆盖语法高亮
      (font-lock-remove-keywords nil keywords))
    (font-lock-flush)))
(add-hook 'smerge-mode-hook #'my/smerge-highlight-markers)


;; ediff ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'ediff) ;; 内置的可视化 diff 工具
;; a    取 A 的内容覆盖 B
;; r b  如果刚才按了 a，恢复 B 这个块被覆盖前的内容
;; w b  保存 B 文件
;; C-l  手动滚动后，按 C-l 围绕当前差异重新对齐

;; (add-hook 'ediff-before-setup-hook 'ediff-save-window-conf)
;; (add-hook 'ediff-quit 'ediff-restore-window-conf)
;; (defvar local-ediff-saved-window-conf nil)
;; (defun ediff-save-window-conf ()
;;   (setq local-ediff-saved-window-conf (current-window-configuration)))
;; (defun ediff-restore-window-conf ()
;;   (when (window-configuration-p local-ediff-saved-window-conf)
;;     (set-window-configuration local-ediff-saved-window-conf)))

(setq ediff-highlight-all-diffs t                                   ;; 高亮所有差异，当前选中的差异更醒目
      ediff-window-setup-function 'ediff-setup-windows-plain        ;; 控制面板和内容显示在同一个 Emacs 框架中
      ediff-split-window-function 'split-window-horizontally        ;; 比较时将两个版本左右并排显示
      ediff-merge-split-window-function 'split-window-horizontally) ;; 合并时将两个待合并的版本左右并排显示

(add-hook 'ediff-keymap-setup-hook
          (lambda ()
            (define-key ediff-mode-map "q" ;; 无需二次确认，直接退出当前 Ediff 会话
                        (lambda (arg)
                          (interactive "P")
                          (setq this-command 'ediff-quit)
                          (ediff-really-quit arg)))))


;; gitignore ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Setup gitignore mode
(require 'conf-mode)
(add-to-list 'auto-mode-alist '("\\.gitignore\\'"     . conf-unix-mode))
(add-to-list 'auto-mode-alist '("\\.gitconfig\\'"     . conf-unix-mode))
(add-to-list 'auto-mode-alist '("\\.gitattributes\\'" . conf-unix-mode))


(provide 'init-git)
;;; init-git.el ends here
