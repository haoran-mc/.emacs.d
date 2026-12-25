;;; init-project.el ---                              -*- lexical-binding: t; -*-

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

(require 'project)

(add-to-list 'project-vc-extra-root-markers "go.mod") ;; 让 Eglot 将同一仓库里的各个 Go 模块识别为独立项目
(add-to-list 'project-vc-extra-root-markers ".project") ;; 手动标记项目根目录

(setq project-switch-commands ;; C-c p p 选定项目后的操作
      '((project-find-file      "Find file" ?f)
        (consult-project-buffer "Buffer"    ?b)
        (consult-ripgrep        "Ripgrep"   ?g)
        (project-dired          "Dired"     ?d)
        (magit-project-status   "Magit"     ?m)
        (project-eshell         "Eshell"    ?e)))

(provide 'init-project)
;;; init-project.el ends here
