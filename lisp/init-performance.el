;;; init-performance.el --- Performance tuning     -*- lexical-binding: t; -*-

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

(setq read-process-output-max (* 4 1024 1024)) ;; 单次最多读取 4 MiB 子进程输出，减少大块 LSP 消息的读取次数
(setq load-prefer-newer t)                     ;; 优先加载较新的 .el 或 .elc 文件

;; 渲染
(setq-default bidi-paragraph-direction 'left-to-right) ;; 固定从左向右排版
(setq bidi-inhibit-bpa t) ;; 跳过双向文本的括号配对计算

(setq inhibit-compacting-font-caches t         ;; GC 时保留字体缓存，减少重新加载字体的卡顿
      redisplay-skip-fontification-on-input t) ;; 当有待处理的用户输入时，暂时跳过语法高亮计算，提高快速滚动和连续输入时的流畅度，代价是高亮可能稍有延迟

(global-so-long-mode 1) ;; 遇到超长行时简化显示，避免卡顿

;; 每 10 分钟检查一次，关闭闲置 30 分钟的 buffer
(with-eval-after-load 'buffer-terminator
  ;; 同时保护未关联文件的临时草稿
  (add-to-list 'buffer-terminator-rules-alist
               '(call-function . (lambda () (when (buffer-modified-p) :keep)))))
(add-hook 'after-init-hook #'buffer-terminator-mode)

;; 垃圾回收
(require 'gcmh)
(setq gcmh-idle-delay 10 ;; 空闲 10 秒后触发垃圾回收
      gcmh-high-cons-threshold (* 300 1024 1024)) ;; 编辑时的 GC 分配阈值为 300 MiB

;; 初始化完成后启用 GCMH，由它接管 GC 阈值。
(add-hook 'after-init-hook #'gcmh-mode)

(provide 'init-performance)
;;; init-performance.el ends here
