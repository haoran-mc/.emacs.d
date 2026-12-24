;;; init-minibuffer.el --- Config for minibuffer completion -*- lexical-binding: t -*-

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

;;; Code:

(setq use-short-answers t) ;; (fset 'yes-or-no-p 'y-or-n-p)

;; Inhibit switching out from `y-or-n-p' and `read-char-choice'
(setq y-or-n-p-use-read-key t
      read-char-choice-use-read-key t)

(setq enable-recursive-minibuffers t) ;; minibuffer 递归调用命令
(setq minibuffer-message-timeout 1)   ;; 显示消息超时的时间

(setq shell-command-prompt-show-cwd t ;; M-!、M-& 显示工作目录
      ;; M-x 过滤不在声明适用范围内的命令
      ;;
      ;; ``` elisp
      ;; (defun foo ()
      ;;   (interactive nil org-mode)
      ;;   (message "foo"))
      ;; ```
      ;;
      ;; M-x foo should only be available in `org-mode` or modes derived from `org-mode`.
      read-extended-command-predicate #'command-completion-default-include-p)

(setq minibuffer-eldef-shorten-default t) ;; shorten "(default ...)" to "[...]"


;; History ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Persist history over Emacs restarts. Vertico sorts by history position.
(require 'savehist)
(savehist-mode 1)
(setq history-length 1000
      savehist-save-minibuffer-history t
      history-delete-duplicates t)   ;; 删除 minibuffer 的重复历史


;; vertico ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; vertical style minibuffer
(require 'vertico)
(add-hook 'after-init-hook 'vertico-mode)
(setq vertico-count 20)


;; orderless ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'orderless)
;; token !test 包含 token，排除 test
;; ,pff        按单词首字母匹配 project-find-file
;; ~abc        模糊匹配 a.*b.*c
;; =foo.bar    字面量匹配，取消正则含义
;; ^init       前缀匹配
;; &go         匹配 Marginalia 显示在候选项右侧的附加信息
(setq orderless-smart-case t
      completion-styles '(orderless basic)
      completion-category-defaults nil ;; use orderless only
      completion-category-overrides nil
      orderless-component-separator #'orderless-escapable-split-on-space)


;; marginalia ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; show description on minibuffer, like this:
;; lisp/      drwxr-xr-x    192  19 mis ago
(require 'marginalia)
(add-hook 'vertico-mode-hook 'marginalia-mode)


;; pinyinlib ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; support Pinyin first character match for orderless, avy etc.
(require 'pinyinlib)
;; make completion support pinyin, refer to
;; https://emacs-china.org/t/vertico/17913/2
(defun completion--regex-pinyin (str)
  (orderless-regexp (pinyinlib-build-regexp-string str)))
(add-to-list 'orderless-matching-styles 'completion--regex-pinyin)


;; consult ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'consult)
(require 'consult-imenu)
(with-eval-after-load 'org (require 'consult-org))

(setq xref-show-xrefs-function #'consult-xref
      xref-show-definitions-function #'consult-xref)

(defun my/imenu-dwim ()
  "Jump to an Org heading or an Imenu entry in the current buffer.
consult-imenu, consult-org-heading, consult-outline"
  (interactive)
  (if (derived-mode-p 'org-mode)
      (consult-org-heading)
    (consult-imenu))) ;; Go 函数、类型，Markdown 标题等

(consult-customize consult-git-grep
                   consult-grep
                   consult-bookmark
                   consult-recent-file
                   consult-buffer :sort nil :preview-key nil) ;; 不预览

(consult-customize consult-fd :sort t :history 'consult--find-history) ;; 根据 file history 排序

(setq consult-fontify-preserve nil      ;; 不保留文本高亮
      consult-async-min-input 2         ;; 两个字符开始搜索
      ;; 异步搜索和输入处理相关参数，我的 macos 性能足够实时处理，所以设置了足够小的时间间隔 0.01，性能不够的机器调大间隔，推荐参数 0.07
      consult-async-input-debounce 0.01 ;; 去抖动时间，判定用户的输入结束，然后发送给搜索软件 rg。性能不够时考虑增大此值减慢发送
      consult-async-input-throttle 0.01 ;; 输入节流时间，搜索软件 rg 处理间隔，和抖动时间相同，所以是实时搜索。性能不够时增大此值减慢查询
      consult-async-refresh-delay 0.01  ;; vertico 列表刷新间隔，设置和 throttle 一样保证 throttle 返回结果就刷新，性能不够时增大此值减慢刷新
      consult-ripgrep-args (concat "rg --ignore-file=" (expand-file-name "~/.emacs.d/.rgignore")
                                   " --hidden"
                                   " --null"
                                   " --line-buffered"
                                   " --color=never"
                                   " --max-columns=1000"
                                   " --path-separator /"
                                   " --smart-case"
                                   " --no-heading"
                                   " --with-filename"
                                   " --line-number"
                                   " --search-zip")
      consult-fd-args `((if (executable-find "fdfind" 'remote)
                            "fdfind" "fd")
                        ,(concat "--ignore-file=" (expand-file-name "~/.emacs.d/.fdignore"))
                        "--full-path"
                        "--color=never"))


(provide 'init-minibuffer)
;;; init-minibuffer.el ends here
