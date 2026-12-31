;;; lang-python.el --- Python -*- lexical-binding: t -*-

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
;; Mode association (autoload python-mode for *.py files)
(require 'python)

;;; Code:
(defun python-mode-delete-trailing-whitespace ()
  "Delete trailing whitespace before saving file."
  (interactive)
  (add-hook 'before-save-hook 'delete-trailing-whitespace nil t))
;; (add-hook 'python-mode-hook 'python-mode-delete-trailing-whitespace)


(defun python/run-current-file (&optional directory)
  "Execute the current python file."
  (interactive
   (list (or (and current-prefix-arg
                  (read-directory-name "Run in directory: " nil nil t))
             default-directory)))
  (when (buffer-file-name)
    (let* ((command (or (and (boundp 'executable-command) executable-command)
                        (concat "python3 " (buffer-file-name))))
           (default-directory directory)
           (compilation-ask-about-save nil))
      (executable-interpret (read-shell-command "Run: " command)))))
(define-key python-mode-map (kbd "C-c C-c") 'python/run-current-file)


;; 区分三个名称相似的工具
;; • pyenv：管理 Python 解释器版本
;; • venv：创建 Python 虚拟环境
;; • pyvenv：Emacs 插件，让 Emacs 使用指定的虚拟环境
;; • uv 可以替代前两者
;;
;;
;; ㈠ 项目管理方式：
;;
;; 1. 使用 pip + venv 管理 Python 项目
;;
;;    python3 -m venv .venv      # 创建虚拟环境
;;    source .venv/bin/activate  # 激活终端环境
;;    pip install requests       # 安装依赖
;;
;;    克隆已有的 pyenv 项目后，项目根目录执行 pip install -r requirements.txt 恢复依赖
;;
;;    Emacs 识别虚拟环境
;;    M-x pyvenv-activate     # 选择项目根目录下的 .venv/，切换项目时重新选择
;;    M-x eglot-reconnect     # 如果 Eglot 已连接，重启 Basedpyright
;;    C-c C-c                 # 默认用 python3 运行当前文件
;;
;; 2. 使用 uv 管理 Python 项目 (brew install uv)
;;
;;    uv init hello-python    # 创建虚拟环境 (自动创建 .venv)
;;    uv add requests         # 安装依赖
;;    uv run main.py          # 终端运行，无需手动激活虚拟环境
;;
;;    克隆已有的 uv 项目后，项目根目录执行 uv sync 恢复依赖
;;
;;    Emacs 识别虚拟环境
;;    M-x pyvenv-activate     # 选择项目根目录下的 .venv/，切换项目时重新选择
;;    M-x eglot-reconnect     # 如果 Eglot 已连接，重启 Basedpyright
;;    C-c C-c                 # 默认用 python3 运行当前文件，也可以改成 uv run main.py
;;
;; 无需提前 (require 'pyvenv)，M-x pyvenv-activate 会自动加载
;;
;; ㈡ 语言服务器
;;
;; Emacs
;;   └── Eglot（LSP Client）
;;         │
;;         │ LSP（Language Server Protocol）
;;         │
;;         ├── gopls               → Go
;;         ├── basedpyright        → Python
;;         ├── rust-analyzer       → Rust
;;         └── clangd              → C/C++
;;
;; python 选择 basedpyright 作为语言服务器


;; lint ruff, formatter.el ruff
(require 'flymake-ruff)
(add-hook 'python-mode-hook #'flymake-ruff-load)
(add-hook 'eglot-managed-mode-hook 'flymake-ruff-load)


;; Default to Python 3. Prefer the versioned Python binaries since some
;; systems stupidly make the unversioned one point at Python 2.
(when (and (executable-find "python3")
           (string= python-shell-interpreter "python"))
  (setq python-shell-interpreter "python3"))

(setenv "PYTHONIOENCODING" "utf-8") ;; run-python print chinese

;; Disable readline based native completion
(setq python-shell-dedicated 'project
      python-indent-guess-indent-offset nil)


;; 因为 pip 不允许全局安装，所以使用 brew/node
;; brew install ruff
;; brew install basedpyright


(provide 'lang-python)
;;; lang-python.el ends here
