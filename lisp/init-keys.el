;;; init-keybindings.el --- keys -*- lexical-binding: t; -*-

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
;; 1. Use lazy-load only in init-keys.el
;; 2. Use only lazy-load in init-keys.el
;; 3. Elsewhere use the native define-key

;;; Require:
(require 'init-hydra)
(require 'lazy-load)

;;; Code:
(lazy-load-unset-keys '("C-x C-f"
                        ;; "C-z" ;; suspend-frame
                        "C-q"
                        "s-T"
                        "s-W"
                        "s-z"
                        "C-\\" "s-c" "s-x" "s-v" "C-6"
                        "M-z" ;; zap-to-char like vim df?
                        "C-t" ;; transpose-chars
                        ;; "M-:" ;; eval-expression
                        ;; "M-<" "M->" ;; beginning-of-buffer end-of-buffer
                        ))


;; here is C-? ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(lazy-load-global-keys '(("C-<return>" . consult-bookmark)) "consult")
(lazy-load-set-keys '(("C-<tab>" . spacemacs/alternate-buffer))) ;; init-funs has be required by init.el
(lazy-load-global-keys '(("C-<backspace>" . crux-kill-line-backwards)) "crux")

(lazy-load-global-keys '(("C-," . goto-last-change)) "goto-last-change")
(lazy-load-global-keys '(("C-." . my/format-code-dwim)) "init-formatter")
(lazy-load-global-keys '(("C-;" . avy-goto-word-0)) "init-avy") ;; evil-avy-goto-word-0 with evil motion
(lazy-load-global-keys '(("C-?" . vundo)) "init-vundo") ;; keep C-/ undo, use C-? vundo instead undo-redo

;; h for help
(lazy-load-set-keys '(("C-h C-f" . find-function)
                      ("C-h C-v" . find-variable)
                      ("C-h C-k" . find-function-on-key)))

(lazy-load-set-keys '(("C-q" . quoted-insert)))

(require 'toggle-one-window)
(with-eval-after-load 'evil
  (define-key evil-normal-state-map (kbd "C-w m") 'toggle-one-window)
  (define-key evil-motion-state-map (kbd "C-w m") 'toggle-one-window))

(lazy-load-global-keys '(("C-\\ |" . split-window-horizontally-instead)
                         ("C-\\ _" . split-window-vertically-instead)) "func-window")


;; here is M-? ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; M-? -> cursor move and mark
(lazy-load-set-keys '(("M-/" . comment-dwim))) ;; dabbrev-expand

(lazy-load-global-keys '(("M-<backspace>" . delete-block-backward)) "delete-block")

(lazy-load-global-keys '(("M-0" . treemacs-select-window)) "init-treemacs")

;; M-g goto
(defhydra hydra-goto (:body-pre (require 'consult) :color blue)
  "goto"
  ("g" consult-goto-line "line")
  ("i" my/imenu-dwim "imenu"))
(lazy-load-set-keys '(("M-g" . hydra-goto/body)))

(lazy-load-set-keys '(("M-l" . my/downcase-word) ;; downcase-word
                      ("M-u" . my/upcase-word))) ;; upcase-word

(lazy-load-global-keys '(("M-s" . symbol-overlay-put)) "init-symbol-overlay") ;; tab-to-tab-stop
(lazy-load-global-keys '(("M-y" . consult-yank-pop)) "consult") ;; yank-pop

(lazy-load-global-keys '(("M-H" . my/scroll-right-half-page)
                         ("M-L" . my/scroll-left-half-page)) "func-cursor")

;; here is s-? ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; s-? -> text operation
;; here are some hyper keys used by yabai on macos
(lazy-load-set-keys '(("s-SPC" . just-one-space))) ;; origin M-SPC

(lazy-load-set-keys '(("s-." . lazycat/remember-init)
                      ("s-," . lazycat/remember-jump)))

(lazy-load-set-keys '(;; resize window
                      ("s-k" . shrink-window)
                      ("s-j" . enlarge-window)
                      ("s-h" . shrink-window-horizontally)
                      ("s-l" . enlarge-window-horizontally)))

(lazy-load-set-keys '(("s-z" . kill-this-buffer)))


;; here is C-c ? ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; a for alone apps
(lazy-load-global-keys '(("C-c a a" . org-agenda)
                         ("C-c x" . org-capture)
                         ("C-c d" . my/org-agenda-T)) "init-org")

(lazy-load-global-keys '(("C-c a f" . fanyi-dwim2)) "fanyi")

(lazy-load-global-keys '(("C-c a i" . gptel)) "init-ai")

;; b for buffer, bookmark
(lazy-load-set-keys '(("C-c b m" . bookmark-set)
                      ("C-c b r" . bookmark-rename)
                      ("C-c b d" . bookmark-delete)
                      ("C-c b s" . bookmark-save)))
(lazy-load-set-keys '(("C-c b x" . my/create-scratch-buffer)))
(lazy-load-global-keys '(("C-c b b" . consult-buffer)) "consult")

;; c for code

;; e for eshell
(lazy-load-global-keys '(("C-c e n" . eshell)) "eshell")


;; f for find
(lazy-load-global-keys '(("C-c f o" . reveal-in-osx-finder)) "reveal-in-osx-finder")
(lazy-load-set-keys '(("C-c f x" . find-file)))

(lazy-load-global-keys '(("C-c f R" . my/rename-current-file)
                         ("C-c f D" . my/delete-current-file)) "func-file")

(lazy-load-global-keys '(("C-c f e" . consult-flymake)
                         ("C-c f f" . consult-fd)
                         ("C-c f g" . consult-ripgrep)
                         ("C-c f m" . consult-mark)
                         ("C-c f r" . consult-recent-file)) "consult")

(lazy-load-global-keys '(("C-c f t" . my/treemacs-add-current-project-workspace-exclusively)) "init-treemacs")

;; g for git
(pretty-hydra-define hydra-git (:title (format "%s Git Commands" (all-the-icons-alltheicon "git"))
                                       :body-pre (require 'magit)
                                       :color blue :quit-key ("q" "C-g"))
  ("Menu" (("m" magit-dispatch "magit menu" :exit t)
           ("f" magit-file-dispatch "file" :exit t))
   "CurFile" (("b" magit-blame-addition "blame" :exit t)
              ("e" (magit-ediff-show-working-tree
                    (or (and buffer-file-name (magit-file-relative-name nil t))
                        (user-error "当前缓冲区没有 Git 跟踪的文件"))) "ediff" :exit t)
              ("l" magit-log-buffer-file "log" :exit t))))
(lazy-load-set-keys '(("C-c g" . hydra-git/body)))

;; h for highlight
(pretty-hydra-define hydra-highlight-hunk (:body-pre (require 'hi-lock) :color blue)
  ("Highlight" (("l" highlight-phrase "phrase" :exit t)
                ("r" highlight-regexp "regexp" :exit t)
                ("u" unhighlight-regexp "unregexp" :exit t))
   "Hunk" (("h" my/diff-hl-find-hunk "find hunk")
           ("n" diff-hl-next-hunk "next hunk")
           ("p" diff-hl-previous-hunk "prev hunk")
           ("s" diff-hl-stage-current-hunk "stage hunk")
           ("d" diff-hl-diff-goto-hunk "diff hunk"))))
(lazy-load-set-keys '(("C-c h" . hydra-highlight-hunk/body)))

;; i for insert
(defhydra hydra-insert (:color blue)
  ("t" hl-todo-insert "todo insert" :column "insert"))
(lazy-load-set-keys '(("C-c i" . hydra-insert/body)))

(lazy-load-global-keys '(("C-c j" . avy-goto-line-below)
                         ("C-c k" . avy-goto-line-above)) "init-avy")

(lazy-load-global-keys '(("C-c K" . symbol-overlay-remove-all)) "init-symbol-overlay")

;; n for narrow

;; o for open
(lazy-load-set-keys '(("C-c o a" . (lambda () (interactive) (find-file ran--algo-file)))
                      ("C-c o i" . (lambda () (interactive) (find-file ran--private-notes)))
                      ("C-c o r" . (lambda () (interactive) (find-file user-init-file)))))
(lazy-load-global-keys '(("C-c o h" . my/httpd-start-currfile)) "init-simple-httpd")
(lazy-load-global-keys '(("C-c o o" . crux-open-with)) "crux")

;; p for project
(lazy-load-global-keys '(("C-c p f" . project-find-file)
                         ("C-c p p" . project-switch-project))
                       ;; C-c p t [project to treemacs] in treemacs
                       "project")

;; r C-c r instead C-x r as inaccessible

;; s for switch
(lazy-load-global-keys '(("C-c s" . my/tab-bar-switch-to-tab)) "init-tab-bar")

;; t for tab
(lazy-load-global-keys '(("C-c t c" . tab-bar-close-tab)
                         ("C-c t r" . tab-bar-rename-tab)
                         ("C-c t h" . tab-bar-move-tab-backward)
                         ("C-c t l" . tab-bar-move-tab)) "init-tab-bar")

;; u for user
(lazy-load-set-keys '(("C-c u f" . my/unfill-paragraph)
                      ("C-c u i" . my/indent-buffer)
                      ("C-c u l" . my/copy-file-path-and-line-number)))

;; y for yasnippet
(lazy-load-global-keys '(("C-c y C-s" . yas-insert-snippet)
                         ("C-c y C-n" . yas-new-snippet)
                         ("C-c y C-v" . yas-visit-snippet-file)) "yasnippet")

;; z for folding unify with vim
(defhydra hydra-yafolding (:body-pre (require 'yafolding) :color blue)
  "folding"
  ("e" yafolding-toggle-element "element")
  ("a" yafolding-show-all "show all")
  ("p" yafolding-go-parent-element "go parent"))
(lazy-load-set-keys '(("C-c z" . hydra-yafolding/body)))


;; here is C-x ? ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(lazy-load-global-keys '(("C-x g" . magit-status)) "magit")


(provide 'init-keys)
;;; init-keys.el ends here
