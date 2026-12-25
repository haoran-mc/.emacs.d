;;; init-eldoc.el --- Eldoc configuration            -*- lexical-binding: t; -*-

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

;; Emacs 默认开启 Eldoc

(setq eldoc-idle-delay 0.05                ;; 避免快速移动时底部提示频繁闪烁
      eldoc-echo-area-use-multiline-p nil) ;; 底部只显示一行

(provide 'init-eldoc)
;;; init-eldoc.el ends here
