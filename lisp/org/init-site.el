;;; init-site.el --- site built by org               -*- lexical-binding: t; -*-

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
(require 'ox)
(require 'ox-html)
(require 'ox-publish)
(require 'init-simple-httpd)
(require 'init-variables)
(require 'url-util)

(setq org-publish-project-alist
      `(("wiki"
         :base-directory ,ran--wiki-org-dir
         ;; :publishing-directory "/ssh:jack@192.168.0.112:~/site/public/"
         ;; .gitignore will ignore .html files, you may not find images after changing it
         :publishing-directory ,ran--wiki-org-dir
         :base-extension "org"
         :exclude "^_[[:word:]-]*.org" ;; regexp exclude files like "_draft-demo-1.org"
         :recursive t
         :publishing-function org-html-publish-to-html ;; Publishing action
         ;; :html-metadata-timestamp-format "%Y-%m-%d" ;; org-html-metadata-timestamp-format
         :author "Haoran Liu"
         :email "haoran.mc@qq.com")
        ("site"
         :base-directory ,ran--site-org-dir
         :publishing-directory ,ran--site-html-dir
         :base-extension "org"
         :exclude "^_[[:word:]-]*.org"     ;; regexp exclude files like "_draft-demo-1.org"
         :recursive t
         :publishing-function org-html-publish-to-html ;; Publishing action
         :author "Haoran Liu"
         :email "haoran.mc@qq.com")))

(defun my/org-preview-in-browser ()
  "Open current buffer as html."
  (interactive)
  (let ((file-path (or (buffer-file-name) (user-error "当前缓冲区没有文件"))))
    (save-buffer)
    (cond
     ;; my site
     ((file-in-directory-p file-path ran--site-org-dir)
      (my/org-export-and-preview file-path ran--site-org-dir ran--site-html-dir))

     ;; wiki dir: too many images, no cp images
     ((file-in-directory-p file-path ran--wiki-org-dir)
      (my/org-export-and-preview file-path ran--wiki-org-dir ran--wiki-org-dir))
     (t
      (my/org-export-to-mydir-and-preview)))))

(defun my/org-open-html-preview (html-file root-dir)
  "Serve HTML-FILE relative to ROOT-DIR on the loopback interface."
  (unless (file-exists-p html-file)
    (user-error "找不到预览文件 %s" html-file))
  (let ((httpd-host 'local)
        (relative-path (file-relative-name html-file root-dir)))
    (my/httpd-start-server 9517 root-dir)
    (browse-url
     (concat "http://127.0.0.1:9517/"
             (mapconcat #'url-hexify-string (split-string relative-path "/") "/")))))

(defun my/org-export-and-preview (file source-dir root-dir)
  "Publish FILE in SOURCE-DIR and preview its HTML under ROOT-DIR."
  (let* ((published-dir (file-name-directory
                         (expand-file-name (file-relative-name file source-dir) root-dir)))
         (html-file (org-export-output-file-name
                     (concat "." org-html-extension) nil published-dir)))
    (org-publish-current-file (not (file-exists-p html-file)))
    (my/org-open-html-preview html-file root-dir)))

(defun my/org-export-to-mydir-and-preview ()
  "Export the current note to the shared preview directory."
  (make-directory ran--my-export-dir t)
  (let ((source-images (expand-file-name "images" default-directory))
        (preview-images (expand-file-name "images" ran--my-export-dir))
        (html-file (org-export-output-file-name
                    (concat "." org-html-extension) nil ran--my-export-dir)))
    (org-export-to-file 'html html-file)
    (unless (file-equal-p source-images preview-images)
      (when (file-directory-p preview-images)
        (delete-directory preview-images t))
      (when (file-directory-p source-images)
        (copy-directory source-images preview-images)))
    (my/org-open-html-preview html-file ran--my-export-dir)))


(defun ran/site-delete-html ()
  "Delete the relative html when it exists."
  (interactive)
  (when (yes-or-no-p "Really delete the relative html?")
    (let ((fileurl (concat ran--site-html-dir "/" (file-name-base (buffer-name)) ".html")))
      (if (file-exists-p fileurl)
          (delete-file fileurl))
      ;; (delete-file (buffer-file-name))
      ;; (kill-this-buffer)
      (message "Delete the relative html done."))))



;; define-minor-mode ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defun my/generate-sitemap (base-dir sitemap-file)
  "Generate a sitemap file for the Org files in BASE-DIR."
  (interactive "DDirectory: \nFOutput Sitemap File: ")
  (let ((files (sort (directory-files-recursively base-dir "\.org$") #'string>)))
    (with-temp-buffer
      (insert "#+TITLE: Blog Articles\n\n")
      (dolist (file files)
        (unless (member (file-name-nondirectory file) '("index.org" "sitemap.org" "404.org"))
          (insert (format "- [[file:%s][%s]]\n" file (file-name-nondirectory file)))))
      (write-region (point-min) (point-max) sitemap-file))))

(defun ran/generate-sitemap ()
  "Generate a sitemap file for the Org files in mysite."
  (interactive)
  (let ((sitemap-file (concat ran--site-org-dir "/sitemap.org")))
    (my/generate-sitemap ran--site-org-dir sitemap-file)
    (org-publish-file sitemap-file)))

(defun my/org-publish-site-file ()
  "Publish the saved buffer if its file is under `ran--site-org-dir'."
  (when (and buffer-file-name
             (file-in-directory-p buffer-file-name ran--site-org-dir))
    (org-publish-current-file)))

(define-minor-mode my/auto-save-and-publish-site-file-mode
  "Toggle auto save and publish current file."
  :global nil
  :lighter ""
  (if my/auto-save-and-publish-site-file-mode
      (add-hook 'after-save-hook #'my/org-publish-site-file :append :local)
    (remove-hook 'after-save-hook #'my/org-publish-site-file :local)))

(add-hook 'org-mode-hook
          (lambda ()
            (when (and buffer-file-name
                       (file-in-directory-p buffer-file-name ran--site-org-dir))
              (my/auto-save-and-publish-site-file-mode 1))))

(provide 'init-site)
;;; init-site.el ends here
