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

(setq org-publish-project-alist
      `(("site"
         ;; :publishing-directory "/ssh:jack@192.168.0.112:~/site/public/"
         ;; .gitignore will ignore .html files, you may not find images after changing it
         :base-directory ,ran--site-org-dir
         :publishing-directory ,ran--site-html-dir
         :base-extension "org"
         :exclude "^_[[:word:]-]*.org"     ;; regexp exclude files like "_draft-demo-1.org"
         :recursive t
         :publishing-function org-html-publish-to-html ;; Publishing action
         ;; :html-metadata-timestamp-format "%Y-%m-%d" ;; org-html-metadata-timestamp-format
         :author "Haoran Liu"
         :email "haoran.mc@qq.com")))

(defun my/org-preview-in-browser ()
  "Publish Site pages or preview a local Org file with embedded images."
  (interactive)
  (let* ((file (or buffer-file-name (user-error "当前缓冲区没有文件")))
         (dir (file-name-directory file))
         (extension (concat "." org-html-extension)))
    (save-buffer)
    (if (file-in-directory-p file ran--site-org-dir)
        (let* ((published (expand-file-name (file-relative-name dir ran--site-org-dir)
                                            ran--site-html-dir))
               (html (org-export-output-file-name extension nil published)))
          (org-publish-current-file (not (file-exists-p html)))
          (my/open-html-preview html ran--site-html-dir))
      (let* ((html (org-export-output-file-name extension nil ran--my-export-dir))
             (content (org-export-as 'html nil nil nil (list :output-file html))))
        (with-temp-buffer
          (insert content)
          (my/write-html-preview html dir))))))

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
