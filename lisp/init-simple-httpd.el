;;; init-simple-httpd.el --- create an emacs web server  -*- lexical-binding: t; -*-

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

;; A great Emacs package which can host your files as a website on
;; your local machine so that you can pull it up in your browser.
(require 'simple-httpd)
(require 'url-util)
(require 'mailcap)
(require 'init-variables)

(defun my/httpd-asset-dir (name)
  "只有本地笔记预览复用博客资源，其他 HTML 从各自的服务根目录读取 NAME。"
  (expand-file-name name
                    (if (equal (directory-file-name httpd-root) ran--my-export-dir)
                        ran--site-html-dir
                      httpd-root)))

;; simple-httpd 在每次请求时计算资源目录，切换 C-c e p 和 C-c o h 时跟随 httpd-root。
(httpd-def-file-servlet css     (my/httpd-asset-dir "css"))
(httpd-def-file-servlet js      (my/httpd-asset-dir "js"))
(httpd-def-file-servlet fonts   (my/httpd-asset-dir "fonts"))
(httpd-def-file-servlet assets  (my/httpd-asset-dir "assets"))
(httpd-def-file-servlet MathJax (my/httpd-asset-dir "MathJax"))

(defun my/httpd-start-server (port root-dir)
  "Start the HTTPD server on PORT with ROOT-DIR as the root directory."
  (httpd-stop)
  (unless (httpd-running-p)
    (setq httpd-port port)
    (setq httpd-root root-dir)
    (httpd-start)))

(defun my/httpd-start-currfile ()
  "Start the HTTPD server on PORT:9517 with CURRENT-DIR as the root directory."
  (interactive)
  (my/httpd-start-server 9517 default-directory)
  (let ((filename (buffer-name)))
    (if (and (buffer-file-name)
             (string-equal (file-name-extension filename) "html"))
        (browse-url (concat "http://127.0.0.1:9517/" (file-name-nondirectory filename)))
      (message "Unsupported file type or no file."))))

(defun my/preview-image-data (src dir)
  "Return a data URI for a local image SRC under DIR."
  (unless (string-match-p "^[a-z]+:\\|^[/~]" src)
    (let* ((path (decode-coding-string (url-unhex-string (encode-coding-string src 'utf-8)) 'utf-8))
           (file (expand-file-name path dir))
           (ext (downcase (or (file-name-extension path) "")))
           (type (or (mailcap-extension-to-mime (if (equal ext "awebp") "webp" ext))
                     (httpd-get-mime ext))))
      (when (and (string-prefix-p "image/" type)
                 (not (file-remote-p file)) (file-in-directory-p file dir)
                 (file-regular-p file) (file-readable-p file))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally file)
          (concat "data:" type ";base64," (base64-encode-string (buffer-string) t)))))))

(defun my/write-html-preview (html-file dir)
  "Embed images from DIR in the current HTML buffer and preview HTML-FILE."
  (make-directory ran--my-export-dir t) ;; 所有本地预览共用一个目录，同名 HTML 直接覆盖
  (goto-char (point-min))
  (while (re-search-forward "<img\\b[^>]*?[[:space:]]src[[:space:]]*=[[:space:]]*[\"']\\([^\"']+\\)[\"']" nil t)
    (when-let ((data (save-match-data (my/preview-image-data (match-string 1) dir))))
      (replace-match data t t nil 1)))
  (let ((coding-system-for-write 'utf-8))
    (write-region (point-min) (point-max) html-file nil 'silent))
  (my/open-html-preview html-file ran--my-export-dir))

(defun my/open-html-preview (html-file root-dir)
  "Serve HTML-FILE relative to ROOT-DIR on the loopback interface."
  (unless (file-exists-p html-file)
    (user-error "找不到预览文件 %s" html-file))
  (let ((httpd-host 'local)
        (relative-path (file-relative-name html-file root-dir)))
    (my/httpd-start-server 9517 root-dir)
    (browse-url
     (concat "http://127.0.0.1:9517/"
             (mapconcat #'url-hexify-string (split-string relative-path "/") "/")))))


(provide 'init-simple-httpd)
;;; init-simple-httpd.el ends here
