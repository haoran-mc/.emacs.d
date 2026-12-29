;;; init-markdown.el --- markdown                    -*- lexical-binding: t; -*-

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

;; markdown ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The markdown mode is awesome! unbeatable
(require 'markdown-mode)
(require 'init-variables)

(setq markdown-enable-wiki-links t
      markdown-italic-underscore t
      markdown-asymmetric-header t
      markdown-make-gfm-checkboxes-buttons t
      markdown-gfm-uppercase-checkbox t
      markdown-fontify-code-blocks-natively t)

(with-no-warnings
  ;; Use `which-key' instead
  (advice-add #'markdown--command-map-prompt :override #'ignore)
  (advice-add #'markdown--style-map-prompt   :override #'ignore))

(defun ran/markdown-insert-ruby-tag (text ruby)
  "Insert ruby tag with `TEXT' and `RUBY' quickly."
  (interactive "sText: \nsRuby: \n")
  (insert (format "<ruby>%s<rp>(</rp><rt>%s</rt><rp>)</rp></ruby>" text ruby)))

(defun ran/markdown-insert-details (title)
  "Insert details tag (collapsible) quickly."
  (interactive "sTitle: ")
  (insert (format "<details><summary>%s</summary>\n\n</details>" title)))


;; markdown-toc ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Table of contents
;; (require 'markdown-toc)


(defun ran/markdown-preview-in-browser ()
  "Preview the current Markdown file using Pandoc and the Org preview server."
  (interactive)
  (require 'init-simple-httpd)
  (let* ((file (or buffer-file-name (user-error "当前缓冲区没有文件")))
         (dir (file-name-directory file))
         (template (expand-file-name "resources/pandoc/markdown-preview.html" user-emacs-directory))
         (html (expand-file-name (concat (file-name-nondirectory file) ".html") ran--my-export-dir)))
    (save-buffer)
    (with-temp-buffer
      (unless (eql 0 (call-process "pandoc" nil '(t nil) nil
                                   "-f" "gfm" "-t" "html5" "--wrap=none" "--template" template
                                   "--toc" "--toc-depth=6" "--highlight-style=zenburn"
                                   "--mathjax=MathJax/cdn.bootcdn.net/ajax/libs/mathjax/3.1.2/es5/tex-mml-chtml.min.js"
                                   "-V" (concat "preview-head:" ran--preview-html-head)
                                   "-M" (concat "pagetitle:" (file-name-base file)) file))
        (user-error "Pandoc 生成 Markdown 预览失败"))
      (my/write-html-preview html dir))))

(define-key markdown-mode-map (kbd "C-c e p") #'ran/markdown-preview-in-browser)
(define-key markdown-mode-map [remap markdown-preview] #'ran/markdown-preview-in-browser)


(provide 'init-markdown)
;;; init-markdown.el ends here
