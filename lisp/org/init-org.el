;;; init-org.el --- Org mode configurations -*- lexical-binding: t -*-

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

;;; Require:
(require 'org)
(require 'org-id)
(require 'org-tempo) ;; <s
(require 'func-org)
(require 'init-variables)

;;; Code:
(setq org-directory ran--org-directory
      org-default-notes-file (expand-file-name "notes.org" org-directory)
      org-list-allow-alphabetical t ;; 允许使用字母作为有序列表
      org-list-demote-modify-bullet '(("+" . "-") ("-" . "+") ;; 有序列表的缩进结构
                                      ("1)" . "1.") ("1." . "a."))
      ;; (org-special-ctrl-a/e t) ;; 插入模式下的快捷键、跳到行首、行尾
      ;; (org-special-ctrl-k t) ;; 插入模式下的快捷键，删除到行尾

      org-catch-invisible-edits 'smart     ;; 对不可见编辑进行捕获的策略为 smart
      org-use-sub-superscripts '{}         ;; 启用 Org Mode 的上下标功能
      org-startup-folded 'showall          ;; 打开文件时，除了代码块都显示
      org-hide-block-startup t             ;; 打开文件时，初始状态隐藏代码块
      org-imenu-depth 6

      ;; heading
      org-insert-heading-respect-content t ;; 在当前子树之后插入新标题
      org-use-property-inheritance t       ;; 子标题会继承父标题的属性
      org-M-RET-may-split-line '((header-line . nil)) ;; M-RET 不分割标题

      ;; link
      org-return-follows-link nil          ;; 使用 M-. 进入 link
      org-link-file-path-type 'relative    ;; 文件链接使用相对路径
      org-id-link-to-org-use-id t          ;; 存储标题链接时自动创建 ID
      org-id-locations-file ran--org-id-locations-file
      org-id-locations-file-relative t     ;; 相对于索引文件保存笔记路径
      org-link-frame-setup '((vm . vm-visit-folder)   ;; 全屏打开链接
                             (vm-imap . vm-visit-imap-folder)
                             (gnus . gnus)
                             (file . find-file)
                             (wl . wl-frame))
      org-file-apps '(("\\.png\\'"     . default)
                      (auto-mode       . emacs)
                      (directory       . emacs)
                      ("\\.mm\\'"      . default)
                      ("\\.x?html?\\'" . default)
                      ("\\.pdf\\'"     . emacs)
                      ("\\.md\\'"      . emacs)
                      ;; ("\\.gif\\'"     . my/open-and-play-gif-image)
                      ("\\.xlsx\\'"    . default)
                      ("\\.svg\\'"     . default)
                      ("\\.pptx\\'"    . default)
                      ("\\.docx\\'"    . default))

      ;; log: set Local Variables in site-learn.
      org-log-into-drawer nil              ;; 将日志放在一个抽屉里 :LOGBOOK:
      org-log-done nil                     ;; 完成任务时自动记录时间
      org-log-note-headings nil            ;; 清空注释标题格式

      ;; beautify
      org-startup-indented t               ;; 标题的子级会相对于父级标题进行缩进，层次结构的视觉效果
      org-ellipsis " ⤵ "                   ;; 设置在折叠文本或被截断的文本中显示省略号的样式 ▼
      org-emphasis-alist `(("*" org-bold)  ;; 在主题中声明、定义
                           ("=" org-verbatim)
                           ("~" org-code)
                           ("/" (:slant italic))
                           ("_" (:underline t))
                           ("+" (:strike-through t)))
      org-goto-interface 'outline-path-completion     ;; org-goto 命令的界面样式
      org-fontify-todo-headline nil        ;; TODO 标签美化
      org-fontify-done-headline nil        ;; DONE 标签美化
      org-columns-default-format           ;; 使用 org-columns 在表格视图查看任务
      "%25ITEM %TODO %SCHEDULED %DEADLINE %3PRIORITY %TAGS %CLOCKSUM %EFFORT{:}"

      ;; priority
      org-priority-highest ?A              ;; 最高优先级是字母 A
      org-priority-lowest ?E               ;; 最低优先级是字母 E
      org-priority-faces '((?A . 'all-the-icons-red)
                           (?B . 'all-the-icons-orange)
                           (?C . 'all-the-icons-yellow)
                           (?D . 'all-the-icons-green)
                           (?E . 'all-the-icons-blue))
      ;; image
      org-image-actual-width '(565)        ;; 统一图片的宽度
      org-startup-with-inline-images nil   ;; 打开文件时不展开内联图片，C-c C-x C-v

      ;; archive 因为 org-archive-location 会将子树的最高 level 设成 top level，所以尽量只 archive top level，保证 level 顺序
      org-archive-location "%s_archive::"

      ;; latex
      org-pretty-entities t ;; 将 \alpha 等显示为对应符号
      org-highlight-latex-and-related '(latex)       ;; 高亮 LaTeX 公式
      org-preview-latex-default-process 'imagemagick ;; C-c C-x C-l org-latex-preview 使用 imagemagick 作为预览公式图像的工具

      ;; todo HOLD(做到一半暂存后面再做，剩余的没有能力继续完成) CANCEL(不做了删除)
      org-todo-keywords '((sequence "TODO(t)" "HOLD(h!)" "|" "DONE(d!)" "CANCEL(c@/!)"))
      org-use-fast-todo-selection 'expert            ;; 快速选择代办状态，输入 "C" 来选择 "CANCEL"
      org-todo-keyword-faces '(("TODO"    :foreground "#FF0000" :weight normal) ;; 和 hl-todo 保持一致
                               ("DONE"    :foreground "#5B6268" :weight normal)
                               ("CANCEL"  :foreground "#5B6268" :weight normal)
                               ("HOLD"    :foreground "#D0BF8F" :weight normal))

      ;; tags, e.g. #+TAGS: keyword in your file
      org-tag-alist '(("@生活" . ?l) ("@课程" . ?k) ("@书籍" . ?b) ("@某项技术" . ?j)) ;; 真实的 tag 太多无法维护，尽量不使用
      org-tags-column 0                    ;; 标签紧跟标题
      org-auto-align-tags nil              ;; 不自动对齐标签
      org-use-tag-inheritance nil
      org-use-fast-tag-selection t
      org-fast-tag-selection-single-key t)

(add-hook 'org-mode-hook
          (lambda ()
            (setq-local time-stamp-start "^#\\+LASTMOD:"
                        time-stamp-end "$"
                        time-stamp-format " %Y-%m-%d %H:%M %a"
                        time-stamp-line-limit 30)
            (add-hook 'before-save-hook #'time-stamp t t)))


(require 'org-agenda)
(setq org-agenda-files ran--org-agenda-files
      org-agenda-block-separator ?─
      org-agenda-time-grid '((daily today require-timed)
                             (800 1000 1200 1400 1600 1800 2000)
                             " ┄┄┄┄┄ " "┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄")
      org-agenda-current-time-string
      "⭠ now ─────────────────────────────────────────────────"
      org-agenda-use-tag-inheritance nil
      org-agenda-span 'week                ;; 将 agenda 的默认时间跨度设置为「一周」
      org-agenda-start-on-weekday 1        ;; 起始日期设为周一
      org-agenda-log-mode-items '(clock)   ;; 仅在日程条目中显示 "clock" 类型的日志
      org-agenda-include-all-todo t        ;; 将所有的待办事项包括在 agenda 中
      org-agenda-time-leading-zero t       ;; 在时间格式中使用前导零，例如 "09:30" 而不是 "9:30"
      calendar-holidays nil                ;; 禁用日历的假日显示，不在 agenda 中显示日历的假日
      org-agenda-columns-add-appointments-to-effort-sum t ;; 将 appointments 的时间包括在任务的工作量总和中
      org-agenda-restore-windows-after-quit t ;; 退出 agenda 视图后恢复到之前的窗口布局
      org-agenda-window-setup 'current-window ;; agenda 视图在当前窗口打开
      org-agenda-custom-commands '(("c" "The most import priority!"
                                    ((tags-todo "+PRIORITY=\"A\"")))
                                   ;; ...other commands here
                                   ))
(defun my/org-agenda-T ()
  "display org-agenda T view, entries withspecial
TODO kwd."
  (interactive)
  (org-agenda nil "T"))


(require 'org-capture)
(setq org-capture-use-agenda-date t ;; capture 创建条目时使用 agenda 的日期
      org-capture-templates-contexts nil ;; 禁用 capture 模板的上下文功能，手动选择模板
      ;; 减少 capture 步骤：
      ;; • 不使用 tag 的选择 %^g
      ;; • todo 项不分散，只保留少数 todo 文件
      ;;
      ;; 使用文件分别任务类型：工作、Emacs、Technology、其他
      ;;
      ;; 1. 任务型："* TODO %^{title}\n:PROPERTIES:\n:CREATED: %U\n:END:\n%?"
      ;; 2. 摘记型（没有标题）："%<%Y.%m.%d %H:%M %a>\n%?\n."
      ;; 3. 摘记型（有标题）："* %<%Y.%m.%d %a %H:%M> - %^{title}\n%?"
      ;; 4. 故事型： "* %^{title}\n:PROPERTIES:\n:CREATED: %U\n:END:\n%?"
      org-capture-templates `(("j" "journay")
                              ("jd" "journay diary" entry (file+datetree "org-diary/diary.org")
                               "* %<%H:%M>\n%?\n")
                              ("jw" "journay work" entry (file+datetree ,ran--work-journay-file)
                               "* %<%H:%M> - %^{title}\n%?")
                              

                              ("t" "todo")
                              ("ti" "todo inbox, 待做全放在这里" entry (file+headline "org-task/t-all.org" "inbox")
                               "* TODO %<%y%m%d %H:%M %a> %^{title}\n%?"
                               :prepend t)
                              ("tc" "todo cs" entry (file+headline "org-task/t-cs.org" "inbox")
                               "* TODO %<%y%m%d %H:%M %a> %^{title}\n%?"
                               :prepend t)
                              ("te" "todo emacs" entry (file+headline "org-task/t-e.org" "inbox")
                               "* TODO %<%y%m%d %H:%M %a> %^{title}\n%?"
                               :prepend t)
                              ("tw" "todo work" entry (file+headline ,ran--work-todo-file "inbox")
                               "* TODO %<%y%m%d %H:%M %a> %^{title}\n%?"
                               :prepend t)
                              

                              ("c" "capture")
                              ("ci" "capture inbox" entry (file+headline "org-capture/c-all.org" "inbox")
                               "* %<%Y.%m.%d %H:%M %a>\n%?\n."
                               :prepend t)
                              ("cz" "capture trivia, 小知识 - 荔枝病" plain (file "org-capture/c-小知识.org")
                               "* %^{title}\n:PROPERTIES:\n:CREATED: %U\n:END:\n%?"
                               :prepend t)
                              ("ce" "capture emacs" entry (file+headline "org-capture/c-emacs.org" "inbox")
                               "* %<%Y.%m.%d %H:%M %a>\n%?"
                               :prepend t)))



(require 'init-org-superstar)

(require 'init-ox)

(require 'init-plantuml) ;; require before org-src

(require 'init-org-src)

(require 'init-org-appear)

(require 'init-site)

(lazy-load-set-keys '(("C-<return>" . bookmark-jump)) org-mode-map)
(lazy-load-local-keys '(("C-," . goto-last-change)) org-mode-map "goto-last-change")

(lazy-load-set-keys '(("M-." . org-open-at-point) ;; xref-find-dfinitions
                      ("M-," . org-mark-ring-goto)) ;; xref-pop-marker-stack
                    org-mode-map)

(lazy-load-set-keys '(("<mouse-3>" . org-open-at-point) ;; xref-find-dfinitions，鼠标右键
                      ("<mouse-4>" . org-mark-ring-goto) ;; xref-pop-marker-stack，鼠标侧键2
                      ("<mouse-5>" . dired-jump)) ;; 鼠标侧键1
                    org-mode-map)

;; e for export
(lazy-load-set-keys '(("C-c e p" . my/org-preview-in-browser)) org-mode-map)

;; i for insert
(defhydra hydra-org-insert (:body-pre (require 'func-insert) :color blue)
  ("!" my/org-insert-stamp-inactive "inactive time" :exit t :column "org-insert")
  ("l" my/dwim-create-link-with-datetime "datetime link" :exit t)
  ("i" my/org-insert-image "image with name" :exit t)
  ("s" my/org-insert-image-with-timestamp "image with time" :exit t)
  ("t" hl-todo-insert "todo insert" :column "insert"))
(lazy-load-set-keys '(("C-c i" . hydra-org-insert/body)) org-mode-map)

;; n for narrow
(lazy-load-local-keys '(("C-c n" . my/org-narrow-dwim)) org-mode-map "func-org")


(provide 'init-org)
;;; init-org.el ends here
