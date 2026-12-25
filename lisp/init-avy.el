;;; init-avy.el --- quick move -*- lexical-binding: t; -*-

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

;;; Code:
(require 'avy)

(setq avy-background t ;; 选择跳点时调暗背景，突出标签
      ;; 单页字符数量一般不会需要超过三个字符定位
      ;; 两个字符定位时，会优先使用倒叙的字符作为开头，建议左手按第一个字符，右手按第二个字符
      ;; ; 是 macvim 中 easymotion 的首字母，这里沿用
      ;; 单字符选择时，把右手下面的几个按键排在前面
      avy-keys '(?j ?i ?o ?k ?l ?c ?x ?z ?n ?m ?h ?p
                    ?a ?w ?e ?s ?d ?f ?\;)
      avy-styles-alist '((avy-isearch . pre))      ;; 增量搜索时优先在匹配文字前显示跳转标签
      avy-case-fold-search nil                     ;; 搜索候选位置时区分大小写
      avy-goto-word-0-regexp "[^ \r\n\t\.]\\{3,\\}") ;; C-; 按空格、回车、换行、TAB 或等号分段，至少 3 个字符才在段首设跳点

(set-default-toplevel-value 'avy-all-windows nil) ;; 默认只在当前窗口显示跳点

(provide 'init-avy)
;;; init-avy.el ends here
