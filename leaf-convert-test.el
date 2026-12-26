;;; leaf-convert-test.el --- Test definitions for leaf-convert  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/leaf-convert.el

;; Copyright (C) 2020  Naoya Yamashita

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Test definitions for `leaf-convert'.


;;; Code:

(require 'cort)
(require 'leaf-convert)
(require 'use-package)
(require 'use-package-chords)


;;; test definitions

(cort-deftest-generate leaf-convert/convert-contents :equal
  '(
    ;; leaf-covnert from nil generates empty leaf
    ((leaf-convert-from-contents
      nil)
     '(leaf leaf-convert))

    ;; leaf-convert--name also accepts symbol
    ((leaf-convert-from-contents
      '((leaf-convert--name . some-package)))
     '(leaf some-package))

    ;; leaf-convert could handle symbol t
    ((leaf-convert-from-contents
      '((disabled . (t))))
     '(leaf leaf-convert
        :disabled t))

    ;; leaf-convert could handle symbol nil
    ((leaf-convert-from-contents
      '((disabled . (nil))))
     '(leaf leaf-convert
        :disabled nil))

    ;; leaf-convert splice values
    ((leaf-convert-from-contents
      '((config . ((leaf-keywords-init)))))
     '(leaf leaf-convert
        :config
        (leaf-keywords-init)))

    ;; leaf-convert splice values (in multi values)
    ((leaf-convert-from-contents
      '((config . ((leaf-keywords-init)
                   (leaf-keywords-teardown)))))
     '(leaf leaf-convert
        :config
        (leaf-keywords-teardown)
        (leaf-keywords-init)))))

(cort-deftest-generate leaf-convert/use-package--getting-started :equal
  '(
    ;; simplest use-package
    ((leaf-convert
      (use-package foo))
     '(leaf foo
        :require t))

    ;; :init keyword
    ((leaf-convert
      (use-package foo
        :init
        (setq foo-variable t)))
     '(leaf foo
        :pre-setq ((foo-variable . t))
        :require t))

    ;; :config keyword
    ((leaf-convert
      (use-package foo
        :init
        (setq foo-variable t)
        :config
        (foo-mode 1)))
     '(leaf foo
        :pre-setq ((foo-variable . t))
        :require t
        :config (foo-mode 1)))

    ;; :comands keyword
    ((leaf-convert    ; TODO
      (use-package color-moccur
        :commands isearch-moccur
        :config
        (use-package moccur-edit)))
     '(leaf color-moccur
        :commands isearch-moccur
        :config
        (with-eval-after-load 'color-moccur
          (use-package moccur-edit))))

    ;; init, :config, :bind
    ((leaf-convert
      (use-package color-moccur
        :commands (isearch-moccur isearch-all)
        :bind (("M-s O" . moccur)
               :map isearch-mode-map
               ("M-o" . isearch-moccur)
               ("M-O" . isearch-moccur-all))
        :init
        (setq isearch-lazy-highlight t)
        :config
        (use-package moccur-edit)))
     '(leaf color-moccur
        :commands isearch-all
        :bind (("M-s O" . moccur)
               (isearch-mode-map
                ("M-o" . isearch-moccur)
                ("M-O" . isearch-moccur-all)))
        :setq ((isearch-lazy-highlight . t))
        :config
        (with-eval-after-load 'color-moccur
          (use-package moccur-edit))))))

(cort-deftest-generate leaf-convert/use-package--keybinding :equal
  '(
    ((leaf-convert
      (use-package ace-jump-mode
        :bind ("C-." . ace-jump-mode)))
     '(leaf ace-jump-mode
        :bind (("C-." . ace-jump-mode))))

    ((leaf-convert
      (use-package hi-lock
        :bind (("M-o l" . highlight-lines-matching-regexp)
               ("M-o r" . highlight-regexp)
               ("M-o w" . highlight-phrase))))
     '(leaf hi-lock
        :bind (("M-o l" . highlight-lines-matching-regexp)
               ("M-o r" . highlight-regexp)
               ("M-o w" . highlight-phrase))))

    ((leaf-convert
      (use-package helm
        :bind (("M-x" . helm-M-x)
               ("M-<f5>" . helm-find-files)
               ([f10] . helm-buffers-list)
               ([S-f10] . helm-recentf))))
     '(leaf helm
        :bind (("M-x" . helm-M-x)
               ("M-<f5>" . helm-find-files)
               ([f10] . helm-buffers-list)
               ([S-f10] . helm-recentf))))

    ((leaf-convert
      (use-package unfill
        :bind ([remap fill-paragraph] . unfill-toggle)))
     '(leaf unfill
        :bind (([remap fill-paragraph] . unfill-toggle))))

    ((leaf-convert
      (use-package helm
        :bind (:map helm-command-map
                    ("C-c h" . helm-execute-persistent-action))))
     '(leaf helm
        :bind ((helm-command-map
                ("C-c h" . helm-execute-persistent-action)))))

    ((leaf-convert
      (use-package term
        :bind (("C-c t" . term)
               :map term-mode-map
               ("M-p" . term-send-up)
               ("M-n" . term-send-down)
               :map term-raw-map
               ("M-o" . other-window)
               ("M-p" . term-send-up)
               ("M-n" . term-send-down))))
     '(leaf term
        :bind (("C-c t" . term)
               (term-mode-map
                ("M-p" . term-send-up)
                ("M-n" . term-send-down))
               (term-raw-map
                ("M-o" . other-window)
                ("M-p" . term-send-up)
                ("M-n" . term-send-down)))))))

(cort-deftest-generate leaf-convert/use-package--modes-and-interpreters :equal
  '(
    ((leaf-convert
      (use-package ruby-mode
        :mode "\\.rb\\'"
        :interpreter "ruby"))
     '(leaf ruby-mode
        :mode ("\\.rb\\'")
        :interpreter ("ruby")))

    ((leaf-convert
      (use-package python
        :mode ("\\.py\\'" . python-mode)
        :interpreter ("python" . python-mode)))
     '(leaf python
        :mode ("\\.py\\'")
        :interpreter ("python")))))

(cort-deftest-generate leaf-convert/use-package--magic-handlers :equal
  '(
    ((leaf-convert
      (use-package pdf-tools
        :magic ("%PDF" . pdf-view-mode)
        :config
        (pdf-tools-install :no-query)))
     '(leaf pdf-tools
        :magic (("%PDF" . pdf-view-mode))
        :config
        (with-eval-after-load 'pdf-tools
          (pdf-tools-install :no-query))))

    ((leaf-convert
      (use-package pdf-tools
        :magic-fallback ("%PDF" . pdf-view-mode)
        :config
        (pdf-tools-install :no-query)))
     '(leaf pdf-tools
        :magic-fallback (("%PDF" . pdf-view-mode))
        :config
        (with-eval-after-load 'pdf-tools
          (pdf-tools-install :no-query))))))

(cort-deftest-generate leaf-convert/use-package--hooks :equal
  '(((leaf-convert
      (use-package ace-jump-mode
        :hook prog-mode))
     '(leaf ace-jump-mode
        :hook (prog-mode-hook)))

    ((leaf-convert
      (use-package ace-jump-mode
        :hook (prog-mode . ace-jump-mode)))
     '(leaf ace-jump-mode
        :hook (prog-mode-hook)))

    ((leaf-convert
      (use-package ace-jump-mode
        :commands ace-jump-mode
        :init
        (add-hook 'prog-mode-hook #'ace-jump-mode)))
     '(leaf ace-jump-mode
        :hook (prog-mode-hook)))

    ((leaf-convert
      (use-package ace-jump-mode
        :hook (prog-mode text-mode)))
     '(leaf ace-jump-mode
        :hook (prog-mode-hook text-mode-hook)))

    ((leaf-convert
      (use-package ace-jump-mode
        :hook ((prog-mode text-mode) . ace-jump-mode)))
     '(leaf ace-jump-mode
        :hook (prog-mode-hook text-mode-hook)))

    ((leaf-convert
      (use-package ace-jump-mode
        :hook ((prog-mode . ace-jump-mode)
               (text-mode . ace-jump-mode))))
     '(leaf ace-jump-mode
        :hook (prog-mode-hook text-mode-hook)))

    ((leaf-convert
      (use-package ace-jump-mode
        :commands ace-jump-mode
        :init
        (add-hook 'prog-mode-hook #'ace-jump-mode)
        (add-hook 'text-mode-hook #'ace-jump-mode)))
     '(leaf ace-jump-mode
        :hook (prog-mode-hook text-mode-hook)))))

(cort-deftest-generate leaf-convert/use-package--package-customization :equal
  (append
   '(
    ((leaf-convert
      (use-package comint
        :custom
        (comint-prompt-regexp "^")
        (comint-buffer-maximum-size 20000 "Increase comint buffer size.")
        (comint-prompt-read-only t "Make the prompt read only.")))
     '(leaf comint
        :custom ((comint-prompt-regexp . "^"))
        :custom* ((comint-buffer-maximum-size 20000 "Increase comint buffer size.")
                  (comint-prompt-read-only t "Make the prompt read only."))
        :require t)))
   (if (version<= "31" emacs-version)
       '(
    ((leaf-convert
      (use-package eruby-mode
        :custom-face
        (eruby-standard-face ((t (:slant italic))))))
     '(leaf eruby-mode
        :init (apply #'face-spec-set (append (backquote (eruby-standard-face ((t (:slant italic))))) '(face-defface-spec)))
        (put 'eruby-standard-face 'face-modified t)
        :require t))

    ((leaf-convert
      (use-package eruby-mode
        :custom-face
        (eruby-standard-face ((t (,(or :slant) italic))))
        (org-level-1 ((t (:bold t :foreground "dodger blue" :height 1.0))))
        (org-level-2 ((t (:bold t :foreground "#edd400" :height 1.0))))))
     '(leaf eruby-mode
        :init (apply #'face-spec-set (append (backquote (eruby-standard-face ((t ((\, (or :slant)) italic))))) '(face-defface-spec)))
        (put 'eruby-standard-face 'face-modified t)
        (apply #'face-spec-set (append (backquote (org-level-1 ((t (:bold t :foreground "dodger blue" :height 1.0))))) '(face-defface-spec)))
        (put 'org-level-1 'face-modified t)
        (apply #'face-spec-set (append (backquote (org-level-2 ((t (:bold t :foreground "#edd400" :height 1.0))))) '(face-defface-spec)))
        (put 'org-level-2 'face-modified t)
        :require t)))
     '(
    ((leaf-convert
      (use-package eruby-mode
        :custom-face
        (eruby-standard-face ((t (:slant italic))))))
     '(leaf eruby-mode
        :custom-face ((eruby-standard-face . '((t (:slant italic)))))
        :require t))

    ((leaf-convert
      (use-package eruby-mode
        :custom-face
        (eruby-standard-face ((t (,(or :slant) italic))))
        (org-level-1 ((t (:bold t :foreground "dodger blue" :height 1.0))))
        (org-level-2 ((t (:bold t :foreground "#edd400" :height 1.0))))))
     '(leaf eruby-mode
        :custom-face
        ((org-level-1 . '((t (:bold t :foreground "dodger blue" :height 1.0))))
         (org-level-2 . '((t (:bold t :foreground "#edd400" :height 1.0)))))
        :init (custom-set-faces
               (backquote (eruby-standard-face ((t ((\, (or :slant)) italic))))))
        :require t))))))

(cort-deftest-generate leaf-convert/use-package--condition-loading :equal
  '(
    ((leaf-convert
      (use-package edit-server
        :if window-system
        :init
        (add-hook 'after-init-hook 'server-start t)
        (add-hook 'after-init-hook 'edit-server-start t)))
     '(leaf edit-server
        :when window-system
        :hook ((after-init-hook . server-start)
               (after-init-hook . edit-server-start))
        :require t))

    ((leaf-convert
      (use-package exec-path-from-shell
        :if (memq window-system '(mac ns))
        :ensure t
        :config
        (exec-path-from-shell-initialize)))
     '(leaf exec-path-from-shell
        :ensure t
        :config
        (when (memq window-system '(mac ns))
          (require 'exec-path-from-shell nil nil)
          (exec-path-from-shell-initialize)
          t)))

    ((leaf-convert
      (use-package ess-site
        :disabled
        :commands R))
     '(leaf ess-site))

    ((leaf-convert
      (use-package abbrev
        :requires foo))
     '(leaf abbrev
        :when (featurep 'foo)
        :require t))

    ((leaf-convert
      (use-package abbrev
        :requires (foo bar baz)))
     '(leaf abbrev
        :unless (member nil (mapcar (function featurep) '(foo bar baz)))
        :require t))))

(cort-deftest-generate leaf-convert/use-package--byte-compiling-your-emacs :equal
  '(
    ((leaf-convert
      (use-package texinfo
        :defines texinfo-section-list
        :commands texinfo-mode
        :init
        (add-to-list 'auto-mode-alist '("\\.texi$" . texinfo-mode))))
     '(leaf texinfo
        :defvar texinfo-section-list
        :mode ("\\.texi$")))

    ((leaf-convert
      (use-package ruby-mode
        :mode "\\.rb\\'"
        :interpreter "ruby"
        :functions inf-ruby-keys
        :config
        (defun my-ruby-mode-hook ()
          (require 'inf-ruby)
          (inf-ruby-keys))

        (add-hook 'ruby-mode-hook 'my-ruby-mode-hook)))
     '(leaf ruby-mode
        :mode ("\\.rb\\'")
        :interpreter ("ruby")
        :config
        (with-eval-after-load 'ruby-mode
          (defun my-ruby-mode-hook ()
            (require 'inf-ruby)
            (inf-ruby-keys))

          (add-hook 'ruby-mode-hook 'my-ruby-mode-hook))))

    ((leaf-convert
      (use-package foo
        :no-require t
        :config
        (message "This is evaluated when `foo' is loaded")))
     '(leaf foo
        :config
        (message "This is evaluated when `foo' is loaded")))))

(cort-deftest-generate leaf-convert/use-package--extending-the-load-path :equal
  '(
    ((leaf-convert
      (use-package ess-site
        :load-path "site-lisp/ess/lisp/"
        :commands R))
     '(leaf ess-site
        :load-path* "site-lisp/ess/lisp/"
        :commands R))))

;; unsupported for now...
;; (cort-deftest-generate leaf-convert/use-package--catching-errors-during-use-package-expansion :equal
;;   '())

(cort-deftest-generate leaf-convert/use-package--diminishing-and-delighting-minor-modes :equal
  '(((leaf-convert
      (use-package abbrev
        :diminish abbrev-mode
        :config
        (if (file-exists-p abbrev-file-name)
            (quietly-read-abbrev-file))))
     '(leaf abbrev
        :require t
        :diminish abbrev-mode
        :config
        (when (file-exists-p abbrev-file-name)
          (quietly-read-abbrev-file))))

    ((leaf-convert
      (use-package rainbow-mode
        :delight))
     '(leaf rainbow-mode
        :require t
        :delight (rainbow-mode nil rainbow-mode)))

    ((leaf-convert
      (use-package autorevert
        :delight auto-revert-mode))
     '(leaf autorevert
        :require t
        :delight (auto-revert-mode nil autorevert)))

    ((leaf-convert
      (use-package projectile
        :delight '(:eval (concat " " (projectile-project-name)))))
     '(leaf projectile
        :require t
        :delight (projectile-mode '(:eval (concat " " (projectile-project-name))) projectile)))

    ((leaf-convert
      (use-package emacs
        :delight
        (auto-fill-function " AF")
        (visual-line-mode)))
     '(leaf emacs
        :require t
        :delight
        (auto-fill-function " AF" emacs)
        (visual-line-mode nil emacs)))))

(cort-deftest-generate leaf-convert/use-package--package-installation :equal
  '(((leaf-convert
      (use-package magit
        :ensure t))
     '(leaf magit
        :ensure t
        :require t))

    ((leaf-convert
      (use-package tex
        :ensure auctex))
     '(leaf tex
        :ensure auctex
        :require t))

    ((leaf-convert
      (use-package auto-package-update
        :config
        (setq auto-package-update-delete-old-versions t)
        (setq auto-package-update-hide-results t)
        (auto-package-update-maybe)))
     '(leaf auto-package-update
        :require t
        :setq ((auto-package-update-delete-old-versions . t)
               (auto-package-update-hide-results . t))
        :config (auto-package-update-maybe)))))

(cort-deftest-generate leaf-convert/use-package--chords :equal
  '(((leaf-convert
      (use-package use-package-chords
        :ensure t
        :config (key-chord-mode 1)))
     '(leaf use-package-chords
        :ensure t
        :require t
        :config (key-chord-mode 1)))

    ((leaf-convert
      (use-package ace-jump-mode
        :chords (("jj" . ace-jump-char-mode)
                 ("jk" . ace-jump-word-mode)
                 ("jl" . ace-jump-line-mode))))
     '(leaf ace-jump-mode
        :commands ace-jump-char-mode ace-jump-word-mode ace-jump-line-mode
        :chord (("jj" . ace-jump-char-mode)
                ("jk" . ace-jump-word-mode)
                ("jl" . ace-jump-line-mode))))))

(cort-deftest-generate leaf-convert/progn :equal
  '(
    ;; accept progn
    ((leaf-convert
      (progn
        (add-to-list 'load-path (locate-user-emacs-file "site-lisp/leaf"))
        (add-to-list 'load-path (locate-user-emacs-file "site-lisp/leaf-keywords"))))
     '(leaf leaf-convert
        :load-path*
        "site-lisp/leaf"
        "site-lisp/leaf-keywords"))

    ;; also accept prog1 and pick up 2th argument as leaf--name if symbol
    ((leaf-convert
      (prog1 'leaf
        (add-to-list 'load-path (locate-user-emacs-file "site-lisp/leaf"))
        (add-to-list 'load-path (locate-user-emacs-file "site-lisp/leaf-keywords"))))
     '(leaf leaf
        :load-path*
        "site-lisp/leaf"
        "site-lisp/leaf-keywords"))

    ;; also accept prog1 and pick up 2th argument as leaf--name if string
    ((leaf-convert
      (prog1 "leaf"
        (add-to-list 'load-path (locate-user-emacs-file "site-lisp/leaf"))
        (add-to-list 'load-path (locate-user-emacs-file "site-lisp/leaf-keywords"))))
     '(leaf leaf
        :load-path*
        "site-lisp/leaf"
        "site-lisp/leaf-keywords"))))

(cort-deftest-generate leaf-convert/load-path :equal
  '(
    ;; add-to-list load-path convert to :load-path keyword
    ((leaf-convert
      (add-to-list 'load-path "~/.emacs.d/local/26.3/site-lisp"))
     '(leaf leaf-convert
        :load-path* "local/26.3/site-lisp"))

    ;; add-to-list load-path using locate-user-emacs-file convert to :load-path*
    ((leaf-convert
      (add-to-list 'load-path (locate-user-emacs-file "site-lisp")))
     '(leaf leaf-convert
        :load-path* "site-lisp"))

    ;; add-to-list load-path using concat user-emacs-directory convert to :load-path*
    ((leaf-convert
      (add-to-list 'load-path (concat user-emacs-directory "site-lisp")))
     '(leaf leaf-convert
        :load-path* "site-lisp"))

    ;; could convert multi add-to-list sexps
    ((leaf-convert
      (add-to-list 'load-path (locate-user-emacs-file "site-lisp/leaf"))
      (add-to-list 'load-path (locate-user-emacs-file "site-lisp/leaf-keywords"))
      (add-to-list 'load-path (locate-user-emacs-file "site-lisp/leaf-convert")))
     '(leaf leaf-convert
        :load-path*
        "site-lisp/leaf"
        "site-lisp/leaf-keywords"
        "site-lisp/leaf-convert"))))

(cort-deftest-generate leaf-convert/config :equal
  '(
    ;; unknown sexp convert to :config
    ((leaf-convert
      (leaf-keywords-init))
     '(leaf leaf-convert
        :config
        (leaf-keywords-init)))))

(cort-deftest-generate leaf-convert/defun :equal
  '(
    ;; declare-function convert to :defun
    ((leaf-convert
      (declare-function leaf "leaf"))
     '(leaf leaf-convert
        :defun (leaf . leaf)))))

(cort-deftest-generate leaf-convert/defvar :equal
  '(
    ;; empty defvar convert to :defvar
    ((leaf-convert
      (defvar leaf-keywords))
     '(leaf leaf-convert
        :defvar leaf-keywords))

    ;; define variable and initialize convert to :setq
    ((leaf-convert
      (defvar leaf-keywords-optional '(:doc :url :tag)))
     '(leaf leaf-convert
        :setq ((leaf-keywords-optional . '(:doc :url :tag)))))))

(cort-deftest-generate leaf-convert/after :equal
  '(
    ;; eval-after-load convert to :after
    ((leaf-convert
      (eval-after-load 'leaf
        '(progn
           (leaf-browser-init))))
     '(leaf leaf
        :after t
        :config
        (leaf-browser-init)))

    ;; with-eval-after-load also convert to :after
    ((leaf-convert
      (with-eval-after-load 'leaf
        (leaf-browser-init)))
     '(leaf leaf
        :after t
        :config
        (leaf-browser-init)))

    ;; eval-after-load chain convert to :after symbols
    ((leaf-convert
      (eval-after-load 'orglyth
        '(eval-after-load 'org
           '(eval-after-load 'leaf
              '(progn
                 (leaf-browser-init))))))
     '(leaf orglyth
        :after t org leaf
        :config
        (leaf-browser-init)))

    ;; if the eval-after-load chain breaks, it will not be converted to the :after keyword
    ((leaf-convert
      (eval-after-load 'orglyth
        '(progn
           (orglyth-setup)
           (eval-after-load 'org
             '(eval-after-load 'leaf
                '(progn
                   (leaf-browser-init)))))))
     '(leaf orglyth
        :after t
        :config
        (orglyth-setup)
        (with-eval-after-load 'org
          (eval-after-load 'leaf
            '(progn
               (leaf-browser-init))))))))

(cort-deftest-generate leaf-convert/setq :equal
  '(
    ;; empty defvar convert to :defvar
    ((leaf-convert
      (defvar leaf-keywords))
     '(leaf leaf-convert
        :defvar leaf-keywords))

    ;; define variable and initialize convert to :setq
    ((leaf-convert
      (defvar leaf-keywords-optional '(:doc :url :tag)))
     '(leaf leaf-convert
        :setq ((leaf-keywords-optional . '(:doc :url :tag)))))

    ;; setq sexp convert to :setq keyword
    ((leaf-convert
      (prog1 'alloc
        (setq gc-cons-threshold 536870912)
        (setq garbage-collection-messages t)))
     '(leaf alloc
        :setq ((gc-cons-threshold . 536870912)
               (garbage-collection-messages . t))))

    ;; right value is non-atom, convert to :config
    ((leaf-convert
      (prog1 'alloc
        (setq gc-cons-threshold (* 512 1024 1024))
        (setq garbage-collection-messages t)))
     '(leaf alloc
        :setq ((garbage-collection-messages . t))
        :config (setq gc-cons-threshold (* 512 1024 1024))))

    ;; support multiple setq
    ((leaf-convert
      (prog1 'alloc
        (setq gc-cons-threshold 536870912
              garbage-collection-messages t)))
     '(leaf alloc
        :setq ((gc-cons-threshold . 536870912)
               (garbage-collection-messages . t))))))

(cort-deftest-generate leaf-convert/setq-default :equal
  '(
    ;; setq-default sexp convert to :setq-default keyword
    ((leaf-convert
      (prog1 'alloc
        (setq-default gc-cons-threshold 536870912)
        (setq-default garbage-collection-messages t)))
     '(leaf alloc
        :setq-default ((gc-cons-threshold . 536870912)
                       (garbage-collection-messages . t))))

    ;; right value is non-atom, convert to :config
    ((leaf-convert
      (prog1 'alloc
        (setq-default gc-cons-threshold (* 512 1024 1024))
        (setq-default garbage-collection-messages t)))
     '(leaf alloc
        :setq-default ((garbage-collection-messages . t))
        :config (setq-default gc-cons-threshold (* 512 1024 1024))))))

(cort-deftest-generate leaf-convert/diminish-rainbow :equal
  '(
    ;; hide minor-mode lighter
    ((leaf-convert
      (prog1 'rainbow-mode
        (diminish 'rainbow-mode)))
     '(leaf rainbow-mode
        :diminish rainbow-mode))

    ;; right value is string, converted cons-cell
    ((leaf-convert
      (prog1 'rainbow-mode
        (diminish 'rainbow-mode "Rbow")))
     '(leaf rainbow-mode
        :diminish (rainbow-mode . "Rbow")))

    ((leaf-convert
      (prog1 'rainbow-mode
        (diminish 'rainbow-mode 'rainbow-mode-lighter)))
     '(leaf rainbow-mode
        :diminish (rainbow-mode . 'rainbow-mode-lighter)))

    ((leaf-convert
      (prog1 'rainbow-mode
        (diminish 'rainbow-mode '(" " "R-" "bow"))))
     '(leaf rainbow-mode
        :diminish (rainbow-mode . '(" " "R-" "bow"))))

    ((leaf-convert
      (prog1 'rainbow-mode
        (diminish 'rainbow-mode '((" " "R-") "/" "bow"))))
     '(leaf rainbow-mode
        :diminish (rainbow-mode . '((" " "R-") "/" "bow"))))

    ((leaf-convert
      (prog1 'rainbow-mode
        (diminish 'rainbow-mode '(:eval (format " Rbow/%s" (+ 2 3))))))
     '(leaf rainbow-mode
        :diminish (rainbow-mode . '(:eval (format " Rbow/%s" (+ 2 3))))))

    ((leaf-convert
      (prog1 'rainbow-mode
        (diminish 'rainbow-mode '(:propertize " Rbow" face '(:foreground "green")))))
     '(leaf rainbow-mode
        :diminish (rainbow-mode . '(:propertize " Rbow" face '(:foreground "green")))))

    ((leaf-convert
      (prog1 'rainbow-mode
        (diminish 'rainbow-mode '(rainbow-mode-mode-linep " Rbow/t" " Rbow/nil"))))
     '(leaf rainbow-mode
        :diminish (rainbow-mode . '(rainbow-mode-mode-linep " Rbow/t" " Rbow/nil"))))

    ((leaf-convert
      (prog1 'rainbow-mode
        (diminish 'rainbow-mode '(2 " Rbow" "/" "s"))))
     '(leaf rainbow-mode
        :diminish (rainbow-mode . '(2 " Rbow" "/" "s"))))))

(cort-deftest-generate leaf-convert/ensure :equal
  '(
    ;; package-install will convert :ensure keyword
    ((leaf-convert
      (prog1 'leaf
        (package-install 'leaf)))
     '(leaf leaf
        :ensure t))

    ;; could convert use-package :ensure t
    ((leaf-convert
      (use-package leaf
        :ensure t))
     '(leaf leaf
        :ensure t
        :require t))

    ;; could convert use-package :ensure argument
    ((leaf-convert
      (use-package tex
        :ensure auctex))
     '(leaf tex
        :ensure auctex
        :require t))

    ;; could convert use-package :ensure arguments
    ((leaf-convert
      (use-package tex
        :ensure t
        :ensure auctex))
     '(leaf tex
        :ensure t auctex
        :require t))))

(cort-deftest-generate leaf-convert/require :equal
  '(
    ;; require will convert :require keyword
    ((leaf-convert
      (prog1 'leaf
        (require 'leaf)))
     '(leaf leaf
        :require t))

    ;; require with no-error will convert :require keyword
    ((leaf-convert
      (prog1 'leaf
        (require 'leaf nil t)))
     '(leaf leaf
        :require t))

    ;; empty use-package will convert :require keyword
    ((leaf-convert
      (use-package tex))
     '(leaf tex
        :require t))

    ;; if second argument is non-nil, cannot convert :require keyword
    ((leaf-convert
      (prog1 'leaf
        (require 'leaf "~/.emacs.d/site-lisp/leaf.el/leaf.el" t)))
     '(leaf leaf
        :config
        (require 'leaf "~/.emacs.d/site-lisp/leaf.el/leaf.el" t)))

    ;; Sexps that are executed before require are placed in the appropriate place
    ((leaf-convert
      (use-package foo
        :init
        (setq foo-variable t)
        (foo-init)
        :config
        (foo-enable)))
     '(leaf foo
        :pre-setq ((foo-variable . t))
        :init (foo-init)
        :require t
        :config (foo-enable)))))

(cort-deftest-generate leaf-convert/commands :equal
  '(
    ;; autoload will convert :commands keyword
    ((leaf-convert
      (autoload #'moccur "color-moccur"))
     '(leaf leaf-convert
        :commands moccur))

    ;; autoload second argumemnt may be symbol
    ((leaf-convert
      (autoload #'moccur 'color-moccur))
     '(leaf leaf-convert
        :commands moccur))

    ;; autoload third, fourth argument are ignored
    ((leaf-convert
      (autoload #'moccur 'color-moccur nil t))
     '(leaf leaf-convert
        :commands moccur))

    ;; unless-autoload pattern also converted :commands
    ((leaf-convert
      (unless (fboundp 'moccur)
        (autoload #'moccur "color-moccur" nil t)))
     '(leaf leaf-convert
        :commands moccur))

    ;; use-package :commands converted :commands
    ((leaf-convert
      (use-package color-moccur
        :commands (isearch-moccur isearch-all)
        :init
        (setq isearch-lazy-highlight t)))
     '(leaf color-moccur
        :commands isearch-moccur isearch-all
        :setq ((isearch-lazy-highlight . t))))))

(cort-deftest-generate leaf-convert/bind :equal
  '(
    ;; global-set-key convert :bind keyword
    ((leaf-convert
      (prog1 'simple
        (global-set-key (kbd "C-h") 'delete-backward-char)))
     '(leaf simple
        :bind (("C-h" . delete-backward-char))))

    ;; global-unset-key convert :bind keyword
    ((leaf-convert
      (prog1 'simple
        (global-unset-key (kbd "M-o"))))
     '(leaf simple
        :bind (("M-o"))))

    ;; define-key to global-map convert :bind keyword
    ((leaf-convert
      (prog1 'simple
        (define-key global-map (kbd "C-h") 'delete-backward-char)))
     '(leaf simple
        :bind (("C-h" . delete-backward-char))))

    ;; define-key nil to unset keybind
    ((leaf-convert
      (prog1 'simple
        (define-key global-map (kbd "C-h") nil)))
     '(leaf simple
        :bind (("C-h" . nil))))

    ;; define-key to specific keymap convert :bind keyword
    ((leaf-convert
      (prog1 'dired
        (define-key dired-mode-map (kbd "C-t") nil)))
     '(leaf dired
        :bind ((dired-mode-map
                ("C-t" . nil)))))

    ;; define-key remap convert :bind keyword
    ((leaf-convert
      (prog1 'dired
        (define-key dired-mode-map [remap next-line] 'dired-next-line)))
     '(leaf dired
        :bind ((dired-mode-map
                ([remap next-line] . dired-next-line)))))

    ;; bind-key convert :bind keyword
    ((leaf-convert
      (prog1 'simple
        (bind-key "C-h" 'delete-backward-char)))
     '(leaf simple
        :bind (("C-h" . delete-backward-char))))

    ;; bind-key specific keymap convert :bind keyword
    ((leaf-convert
      (prog1 'simple
        (bind-key "C-h" 'delete-backward-char prog-mode-map)))
     '(leaf simple
        :bind ((prog-mode-map
                ("C-h" . delete-backward-char)))))

    ;; simple bind-keys convert :bind keyword
    ((leaf-convert
      (prog1 'dired
        (bind-keys :map dired-mode-map
                   ("o" . dired-omit-mode)
                   ("a" . some-custom-dired-function))))
     '(leaf dired
        :bind ((dired-mode-map
                ("o" . dired-omit-mode)
                ("a" . some-custom-dired-function)))))

    ((leaf-convert
      (prog1 'custom
        (defun my-leaf-convert-command ()
          (message "hi"))
        (bind-key "M-*" 'my-leaf-convert-command)))
     '(leaf custom
        :preface
        (defun my-leaf-convert-command ()
          (message "hi"))
        :bind (("M-*" . my-leaf-convert-command))))

    ((leaf-convert
      (global-set-key (kbd "C-c l") '(lambda () (interactive)
                                       (ispell-change-dictionary "american"))))
     '(leaf leaf-convert
        :config
        (global-set-key (kbd "C-c l") '(lambda () (interactive)
                                         (ispell-change-dictionary "american")))))

    ((leaf-convert
      (global-set-key "\C-x\i" 'indent-region))
     '(leaf leaf-convert
        :bind (("\C-x\i" . indent-region))))))

(cort-deftest-generate leaf-convert/bind* :equal
  '(
    ;; bind-key* convert :bind* keyword
    ((leaf-convert
      (prog1 'simple
        (bind-key* "C-h" 'delete-backward-char)))
     '(leaf simple
        :bind* (("C-h" . delete-backward-char))))))

(cort-deftest-generate leaf-convert/leaf-key :equal
  '(
    ;; leaf-key convert :bind keyword
    ((leaf-convert
      (leaf-key "M-s O" #'moccur)
      (leaf-key "M-o" #'isearch-moccur))
     '(leaf leaf-convert
        :bind (("M-s O" . moccur)
               ("M-o" . isearch-moccur))))

    ;; leaf-keys convert :bind keyword
    ((leaf-convert
      (leaf-keys ("M-s O" . moccur)))
     '(leaf leaf-convert
        :bind (("M-s O" . moccur))))

    ;; leaf-keys convert :bind keyword
    ((leaf-convert
      (leaf-keys (("M-s O" . moccur)
                  ("M-o"   . isearch-moccur))))
     '(leaf leaf-convert
        :bind (("M-s O" . moccur)
               ("M-o" . isearch-moccur))))

    ;; leaf :bind keyword convert :bind keyword again
    ((leaf-convert
      (leaf term
        :bind (("C-c t" . term)
               (term-mode-map
                ("M-p" . term-send-up)
                ("M-n" . term-send-down))
               (term-raw-map
                ("M-o" . other-window)
                ("M-p" . term-send-up)
                ("M-n" . term-send-down)))))
     '(leaf term
        :bind (("C-c t" . term)
               (term-mode-map
                :package term
                ("M-p" . term-send-up)
                ("M-n" . term-send-down))
               (term-raw-map
                :package term
                ("M-o" . other-window)
                ("M-p" . term-send-up)
                ("M-n" . term-send-down)))))))

(cort-deftest-generate leaf-convert/mode :equal
  '(
    ;; add-to-list 'auto-mode-alist to :mode keyword
    ((leaf-convert
      (prog1 'ruby-mode
        (add-to-list 'auto-mode-alist '("\\.rb\\'" . ruby-mode))))
     '(leaf ruby-mode
        :mode ("\\.rb\\'")))))

(cort-deftest-generate leaf-convert/interpreter :equal
  '(
    ;; add-to-list 'interpreter-alist to :interpreter keyword
    ((leaf-convert
      (prog1 'ruby-mode
        (add-to-list 'interpreter-mode-alist '("ruby" . ruby-mode))))
     '(leaf ruby-mode
        :interpreter ("ruby")))))

(cort-deftest-generate leaf-convert/magic :equal
  '(
    ;; add-to-list 'magic-mode-alist to :magic keyword
    ((leaf-convert
      (prog1 'pdf-tools
        (add-to-list 'magic-mode-alist '("%PDF" . pdf-view-mode))))
     '(leaf pdf-tools
        :magic (("%PDF" . pdf-view-mode))))))

(cort-deftest-generate leaf-convert/magic-fallback :equal
  '(
    ;; add-to-list 'magic-fallback-mode-alist to :magic-fallback keyword
    ((leaf-convert
      (prog1 'pdf-tools
        (add-to-list 'magic-fallback-mode-alist '("%PDF" . pdf-view-mode))))
     '(leaf pdf-tools
        :magic-fallback (("%PDF" . pdf-view-mode))))))

(cort-deftest-generate leaf-convert/hook :equal
  '(
    ;; add-hook convert to :hook keyword
    ((leaf-convert
      (prog1 'ace-jump-mode
        (add-hook 'prog-mode-hook #'ace-jump-mode)))
     '(leaf ace-jump-mode
        :hook (prog-mode-hook)))

    ;; add-hook symbol also convert to :hook keyword
    ((leaf-convert
      (prog1 'ace-jump-mode
        (add-hook 'prog-mode-hook 'ace-jump-mode)))
     '(leaf ace-jump-mode
        :hook (prog-mode-hook)))))

(cort-deftest-generate leaf-convert/custom :equal
  '(
    ;; customize-set-variable convert to :custom keyword
    ((leaf-convert
      (prog1 'comint
        (customize-set-variable 'comint-prompt-regexp "^")))
     '(leaf comint
        :custom ((comint-prompt-regexp . "^"))))

    ;; ignore use-package template comment
    ((leaf-convert
      (prog1 'comint
        (customize-set-variable 'comint-prompt-regexp "^" "Customized with use-package comint")))
     '(leaf comint
        :custom ((comint-prompt-regexp . "^"))))

    ;; custom-set-variables also convert :custom keyword
    ((leaf-convert
      (prog1 'comint
        (custom-set-variables
         '(comint-buffer-maximum-size 20000)
         '(comint-prompt-read-only t))))
     '(leaf comint
        :custom ((comint-buffer-maximum-size . 20000)
                 (comint-prompt-read-only . t))))

    ((leaf-convert
      (prog1 'comint
        (custom-set-variables
         `(comint-buffer-maximum-size ,(* 256 256))
         `(comint-prompt-read-only t)
         `(leaf-keywords-optional '(:doc :url :tag)))))
     '(leaf comint
        :custom ((comint-prompt-read-only . t)
                 (leaf-keywords-optional . '(:doc :url :tag)))
        :config
        (custom-set-variables
         `(comint-buffer-maximum-size ,(* 256 256)))))))

(cort-deftest-generate leaf-convert/custom* :equal
  '(
    ;; if comment is non-nil, convert to custom*
    ((leaf-convert
      (prog1 'comint
        (customize-set-variable 'comint-buffer-maximum-size 20000 "Increase comint buffer size.")))
     '(leaf comint
        :custom* ((comint-buffer-maximum-size 20000 "Increase comint buffer size."))))

    ;; custom-set-variables also convert :custom* keyword
    ((leaf-convert
      (prog1 'comint
        (custom-set-variables
         '(comint-buffer-maximum-size 20000 "Increase comint buffer size.")
         '(comint-prompt-read-only t "Make the prompt read only."))))
     '(leaf comint
        :custom* ((comint-buffer-maximum-size 20000 "Increase comint buffer size.")
                  (comint-prompt-read-only t "Make the prompt read only."))))))

(cort-deftest-generate leaf-convert/custom-face :equal
  '(
    ;; if comment is non-nil, convert to custom*
    ((leaf-convert
      (prog1 'auto-complete
        (custom-set-faces
         '(ac-candidate-face ((t (:background "dark orange" :foreground "white"))))
         '(ac-selection-face ((t (:background "blue" :foreground "white")))))))
     '(leaf auto-complete
        :custom-face ((ac-candidate-face . '((t (:background "dark orange" :foreground "white"))))
                      (ac-selection-face . '((t (:background "blue" :foreground "white")))))))))

(cort-deftest-generate leaf-convert/when :equal
  '(
    ;; when convert to :when keyword
    ((leaf-convert
      (prog1 'jupyter
        (when (executable-find "jupyter")
          (package-install 'jupyter)
          (require 'jupyter))))
     '(leaf jupyter
        :when (executable-find "jupyter")
        :ensure t
        :require t))

    ;; when and convert to multi value :when keyword
    ((leaf-convert
      (prog1 'jupyter
        (when (and (executable-find "python") (executable-find "jupyter"))
          (package-install 'jupyter)
          (require 'jupyter))))
     '(leaf jupyter
        :when (executable-find "python") (executable-find "jupyter")
        :ensure t
        :require t))))

(cort-deftest-generate leaf-convert/unless :equal
  '(
    ;; unless convert to :unless keyword
    ((leaf-convert
      (prog1 'servert
        (unless (server-running-p)
          (server-start))))
     '(leaf servert
        :unless (server-running-p)
        :config (server-start)))))

(cort-deftest-generate leaf-convert/if :equal
  '(
    ;; if convert to :when keyword only second argument
    ((leaf-convert
      (prog1 'jupyter
        (if (executable-find "jupyter")
            (progn
              (package-install 'jupyter)
              (require 'jupyter)))))
     '(leaf jupyter
        :when (executable-find "jupyter")
        :ensure t
        :require t))

    ;; if with not convert to :unless keyword only second argument
    ((leaf-convert
      (prog1 'jupyter
        (if (not (executable-find "jupyter"))
            (progn
              (package-install 'jupyter)
              (require 'jupyter)))))
     '(leaf jupyter
        :unless (executable-find "jupyter")
        :ensure t
        :require t))

    ;; if second argument is nil convert to leaf keyword
    ((leaf-convert
      (prog1 'jupyter
        (if (not (executable-find "jupyter"))
            nil
          (package-install 'jupyter)
          (require 'jupyter))))
     '(leaf jupyter
        :when (executable-find "jupyter")
        :ensure t
        :require t))

    ;; if second, theird argument is non-nil, convert to :config
    ((leaf-convert
      (prog1 'jupyter
        (if (executable-find "jupyter")
            (progn
              (package-install 'jupyter)
              (require 'jupyter))
          (warn "jupyter is not found"))))
     '(leaf jupyter
        :config
        (if (executable-find "jupyter")
            (progn
              (package-install 'jupyter)
              (require 'jupyter))
          (warn "jupyter is not found"))))))

(cort-deftest-generate leaf-convert/diminish :equal
  '(
    ;; simple diminish convert just symbol in :diminish
    ((leaf-convert
      (diminish 'jiggle-mode))
     '(leaf leaf-convert
        :diminish jiggle-mode))

    ;; if specify custom string convert cons cell in :diminish
    ((leaf-convert
      (diminish 'abbrev-mode "Abv"))
     '(leaf leaf-convert
        :diminish (abbrev-mode . "Abv")))))

(cort-deftest-generate leaf-convert/delight :equal
  '(
    ;; simple delight convert just symbol in :delight
    ((leaf-convert
      (delight 'jiggle-mode))
     '(leaf leaf-convert
        :delight jiggle-mode))

    ;; if specify custom string convert list in :diminish
    ((leaf-convert
      (delight 'abbrev-mode " Abv" "abbrev"))
     '(leaf leaf-convert
        :delight (abbrev-mode " Abv" "abbrev")))

    ;; modify majro-mode string is well converted
    ((leaf-convert
      (delight 'emacs-lisp-mode "Elisp" :major))
     '(leaf leaf-convert
        :delight (emacs-lisp-mode "Elisp" :major)))

    ;; multiple arg is well converted
    ((leaf-convert
      (delight '((abbrev-mode " Abv" "abbrev")
                 (smart-tab-mode " \\t" "smart-tab")
                 (eldoc-mode nil "eldoc")
                 (rainbow-mode)
                 (overwrite-mode " Ov" t)
                 (emacs-lisp-mode "Elisp" :major))))
     '(leaf leaf-convert
        :delight
        (abbrev-mode " Abv" "abbrev")
        (smart-tab-mode " \\t" "smart-tab")
        (eldoc-mode nil "eldoc")
        rainbow-mode
        (overwrite-mode " Ov" t)
        (emacs-lisp-mode "Elisp" :major)))))

(cort-deftest-generate leaf-convert/chord :equal
  '(
    ;; key-chord-define-global convert :chord
    ((leaf-convert
      (key-chord-define-global "hj" 'undo))
     '(leaf leaf-convert
        :chord (("hj" . undo))))

    ;; key-chord-define vector convert :chord
    ((leaf-convert
      (key-chord-define-global [?h ?j]  'undo))
     '(leaf leaf-convert
        :chord (([104 106] . undo))))

    ;; bind-chord convert :chord
    ((leaf-convert
      (bind-chord "jj" 'ace-jump-char-mode))
     '(leaf leaf-convert
        :chord (("jj" . ace-jump-char-mode))))))

(cort-deftest-generate leaf-convert/mode-line-structp :equal
  ;; see https://github.com/myrjola/diminish.el
  '(((leaf-convert--mode-line-structp " Rbow") t)
    ((leaf-convert--mode-line-structp ''rainbow-mode-lighter) t)
    ((leaf-convert--mode-line-structp ''(" " "R-" "bow")) t)
    ((leaf-convert--mode-line-structp ''((" " "R") "/" "bow")) t)
    ((leaf-convert--mode-line-structp ''(:eval (format " Rbow/%s" (+ 2 3)))) t)
    ((leaf-convert--mode-line-structp ''(:propertize " Rbow" face '(:foreground "green"))) t)
    ((leaf-convert--mode-line-structp ''(rainbow-mode-mode-linep " Rbow/t" " Rbow/nil")) t)
    ((leaf-convert--mode-line-structp ''(3 " Rbow" "/" "s")) t)))

(cort-deftest-generate leaf-convert/modern-elisp :equal
  '(((leaf-convert
      (prog1 'demo
        (keymap-global-set "C-c d" #'display-line-numbers-mode)
        (keymap-set emacs-lisp-mode-map "C-c e" #'eval-buffer)
        (setopt fill-column 80
                sentence-end-double-space nil)))
     '(leaf demo
        :bind (("C-c d" . display-line-numbers-mode)
               (emacs-lisp-mode-map ("C-c e" . eval-buffer)))
        :config (setopt fill-column 80 sentence-end-double-space nil)))
    ((leaf-convert
      (keymap-set (current-local-map) key #'eval-buffer))
     '(leaf leaf-convert :config (keymap-set (current-local-map) key #'eval-buffer)))
    ((leaf-convert-from-use-package (use-package foo :defer t))
     '(leaf foo))
    ((leaf-convert (custom-set-variables `(fill-column 80)))
     '(leaf leaf-convert :custom ((fill-column . 80))))))

(cort-deftest-generate leaf-convert/keymap-unset :equal
  '(((leaf-convert
      (keymap-global-unset "C-c d")
      (keymap-unset demo-mode-map "C-c e" nil))
     '(leaf leaf-convert
        :bind (("C-c d") (demo-mode-map ("C-c e")))))
    ((leaf-convert
      (keymap-global-unset "C-c d" t)
      (keymap-unset demo-mode-map "C-c e" remove)
      (keymap-unset (current-local-map) "C-c f")
      (keymap-unset demo-mode-map dynamic-key))
     '(leaf leaf-convert
        :config
        (keymap-global-unset "C-c d" t)
        (keymap-unset demo-mode-map "C-c e" remove)
        (keymap-unset (current-local-map) "C-c f")
        (keymap-unset demo-mode-map dynamic-key)))
    ((leaf-convert
      (define-key demo-mode-map (kbd dynamic-key) #'demo)
      (global-set-key (kbd (concat "C-c " suffix)) #'demo)
      (global-unset-key (kbd dynamic-key))
      (bind-key dynamic-key #'demo demo-mode-map))
     '(leaf leaf-convert
        :config
        (define-key demo-mode-map (kbd dynamic-key) #'demo)
        (global-set-key (kbd (concat "C-c " suffix)) #'demo)
        (global-unset-key (kbd dynamic-key))
        (bind-key dynamic-key #'demo demo-mode-map)))))

(defvar leaf-convert-test-keymap nil
  "Temporary keymap used to evaluate converted bindings.")

(when (fboundp 'keymap-unset)
  (cort-deftest-generate leaf-convert/keymap-unset-inheritance :equal
    '(((let ((parent (make-sparse-keymap))
             (leaf-convert-test-keymap (make-sparse-keymap))
             (leaf-key-bindlist nil))
         (define-key parent (kbd "x") #'ignore)
         (set-keymap-parent leaf-convert-test-keymap parent)
         (eval (leaf-convert (keymap-unset leaf-convert-test-keymap "x")) t)
         (let ((unset (lookup-key leaf-convert-test-keymap (kbd "x"))))
           (eval (leaf-convert (keymap-unset leaf-convert-test-keymap "x" t)) t)
           (list unset (lookup-key leaf-convert-test-keymap (kbd "x")))))
       '(nil ignore)))))

(cort-deftest-generate leaf-convert/effect-order :equal
  '(((leaf-convert (setq x 1) (before) (require 'a) (require 'b))
     '(leaf leaf-convert :pre-setq ((x . 1)) :init (before) :require a b))
    ((leaf-convert (before) (require 'a) (between) (require 'b) (after))
     '(leaf leaf-convert :init (before) :require a :config (between) (require 'b) (after)))
    ((leaf-convert (when a (foo)) (bar) (when a (foo)))
     '(leaf leaf-convert :config (when a (foo)) (bar) (when a (foo))))
    ((leaf-convert (when (and) (foo) (bar)))
     '(leaf leaf-convert :config (foo) (bar)))
    ((leaf-convert (unless (and) (foo) (bar))) '(leaf leaf-convert))
    ((leaf-convert (when (and))) '(leaf leaf-convert))
    ((leaf-convert (unless (and))) '(leaf leaf-convert))
    ((leaf-convert (tick) (tick))
     '(leaf leaf-convert :config (tick) (tick)))
    ((leaf-convert (setq x 1) (setq x 2) (setq x 1))
     '(leaf leaf-convert :setq ((x . 1) (x . 2) (x . 1))))
    ((leaf-convert (global-set-key "a" 'foo) (global-set-key "a" 'bar)
                   (global-set-key "a" 'foo))
     '(leaf leaf-convert :bind (("a" . foo) ("a" . bar) ("a" . foo))))
    ((leaf-convert (bind-keys :map demo-map ("a" . foo) ("a" . bar) ("a" . foo)))
     '(leaf leaf-convert :bind ((demo-map ("a" . foo) ("a" . bar) ("a" . foo)))))
    ((leaf-convert (bind-chord dynamic 'undo) (bind-chord dynamic 'undo nil)
                   (key-chord-define-global dynamic 'undo))
     '(leaf leaf-convert :config (bind-chord dynamic 'undo) (bind-chord dynamic 'undo nil)
            (key-chord-define-global dynamic 'undo)))
    ((leaf-convert-from-contents '((auth-setq-default (a . b))))
     '(leaf leaf-convert :auth-setq-default ((a . b))))))

(cort-deftest-generate leaf-convert/form-edge-cases :equal
  '(((leaf-convert
      (setq demo-first (compute-value) demo-second demo-first))
     '(leaf leaf-convert
        :config (setq demo-first (compute-value) demo-second demo-first)))
    ((leaf-convert (setq-default demo-value 1 demo-value 2 demo-value 1))
     '(leaf leaf-convert
        :config (setq-default demo-value 1 demo-value 2 demo-value 1)))
    ((leaf-convert (setq demo-value 1 incomplete)
                   (setq demo-value 1 . improper))
     '(leaf leaf-convert
        :config (setq demo-value 1 incomplete)
        (setq demo-value 1 . improper)))
    ((leaf-convert
      (add-hook 'demo-hook #'demo-fn 10)
      (add-hook 'demo-hook #'other-fn hook-depth)
      (add-hook 'demo-hook #'local-fn nil t))
     '(leaf leaf-convert
        :config
        (add-hook 'demo-hook #'demo-fn 10)
        (add-hook 'demo-hook #'other-fn hook-depth)
        (add-hook 'demo-hook #'local-fn nil t)))
    ((leaf-convert
      (customize-set-variable 'demo-option 3 nil)
      (customize-set-variable 'demo-commented 4 comment)
      (custom-set-variables '(demo-now 5 t)
                            '(demo-later 6 nil)
                            '(demo-computed (compute-value))
                            '(demo-complete 7 t (demo) "Keep this.")))
     '(leaf leaf-convert
        :custom ((demo-option . 3))
        :config
        (customize-set-variable 'demo-commented 4 comment)
        (custom-set-variables '(demo-now 5 t))
        (custom-set-variables '(demo-later 6 nil))
        (custom-set-variables '(demo-computed (compute-value)))
        (custom-set-variables '(demo-complete 7 t (demo) "Keep this."))))))

(cort-deftest-generate leaf-convert/replace :equal
  '(((with-temp-buffer
       (insert "(setq fill-column 80) ;; trailing comment")
       (leaf-convert-buffer-replace)
       (read (buffer-string)))
     '(leaf leaf-convert :setq ((fill-column . 80))))
    ((with-temp-buffer
       (insert ";; -*- lexical-binding: t; -*-\n\n(setq fill-column 80)\n")
       (leaf-convert-buffer-replace)
       (buffer-string))
     ";; -*- lexical-binding: t; -*-\n\n(leaf leaf-convert\n  :setq ((fill-column . 80)))\n")
    ((with-temp-buffer
       (insert ";; before\n(setq fill-column 80)\n;; after\n")
       (goto-char (point-min))
       (forward-line 2)
       (set-mark (point))
       (forward-line -1)
       (call-interactively #'leaf-convert-region-replace)
       (buffer-string))
     ";; before\n(leaf leaf-convert\n  :setq ((fill-column . 80)))\n;; after\n")
    ((with-temp-buffer
       (insert "(setq fill-column 80)\n;; after\n")
       (goto-char (point-min))
       (forward-line 1)
       (let ((current-prefix-arg '(4)))
         (leaf-convert-region-replace (point-min) (point)))
       (buffer-string))
     "(setq fill-column 80)\n(leaf leaf-convert\n  :setq ((fill-column . 80)))\n;; after\n")
    ((with-temp-buffer
       (let ((input "(setq fill-column 80)) (message \"ignored\")"))
         (insert input)
         (list (condition-case err
                   (leaf-convert-buffer-replace)
                 (user-error (car err)))
               (equal input (buffer-string)))))
     '(user-error t))
    ((with-temp-buffer
       (insert "(setq fill-column")
       (condition-case err
           (leaf-convert-buffer-replace)
         (end-of-file (list (car err) (buffer-string)))))
     '(end-of-file "(setq fill-column"))))

(cort-deftest-generate leaf-convert/preview :equal
  '(((with-temp-buffer
       (let ((source "(setq fill-column 80) ;; preview only")
             (displayed nil))
         (insert source)
         (unwind-protect
             (cl-letf (((symbol-function 'pop-to-buffer)
                        (lambda (buffer &rest _) (setq displayed buffer))))
               (call-interactively #'leaf-convert-buffer-pop)
               (list (equal source (buffer-string))
                     (with-current-buffer displayed
                       (and buffer-read-only
                            (eq major-mode 'help-mode)
                            (string-match-p (regexp-quote source) (buffer-string))
                            (string-match-p ":setq" (buffer-string))
                            t))))
           (when (buffer-live-p displayed) (kill-buffer displayed)))))
     '(t t))
    ((with-temp-buffer
       (let ((source ";; comments only"))
         (insert source)
         (list (condition-case err
                   (leaf-convert-region-replace (point-min) (point-max))
                 (user-error (car err)))
               (condition-case err
                   (leaf-convert-region-pop (point-min) (point-max))
                 (user-error (car err)))
               (equal source (buffer-string)))))
     '(user-error user-error t))))

(when (and (fboundp 'package-vc-install)
           (fboundp 'use-package-handler/:vc))
  (cort-deftest-generate leaf-convert/use-package-vc :equal
    '(((let ((byte-compile-current-file t)
               (macroexpand-all-environment
                '((declare-function . byte-compile-macroexpand-declare-function))))
         (cl-letf (((symbol-function 'package-vc-install)
                    (lambda (&rest _) (error "Unexpected installation during conversion"))))
           (leaf-convert-from-use-package
            (use-package demo :vc (:url "https://example.com/demo.git" :rev :newest)
                         :defer t))))
       '(leaf demo :vc (demo :url "https://example.com/demo.git")))
      ((let ((calls nil))
         (cl-letf (((symbol-function 'package-vc-install)
                    (lambda (&rest args) (push args calls)))
                   ((symbol-function 'package-installed-p) #'ignore))
           (let ((form (leaf-convert
                        (use-package demo :vc (:url "https://example.com/demo.git" :rev "v1")
                                     :defer t))))
             (list calls (progn (eval form) calls)))))
       '(nil (((demo :url "https://example.com/demo.git") "v1")))))))

(when (and (fboundp 'package-vc-install)
           (fboundp 'use-package-handler/:vc))
  (cort-deftest-generate leaf-convert/use-package-vc-without-leaf-support :equal
    '(((progn
         (unless leaf-keywords-init-frg (leaf-keywords-init))
         (let ((leaf-keywords (cl-loop for (key value) on leaf-keywords by #'cddr
                                       unless (eq key :vc) append (list key value))))
           (leaf-convert-from-use-package
            (use-package demo :vc (:url "https://example.com/demo.git" :rev :newest)
                         :defer t))))
       '(leaf demo
          :config
          (unless (package-installed-p 'demo)
            (package-vc-install '(demo :url "https://example.com/demo.git") nil)))))))

(cort-deftest-generate leaf-convert/custom-face-splice :equal
  '(((leaf-convert (custom-set-faces `(default ((t ,@demo-attributes)))))
     '(leaf leaf-convert
        :config (custom-set-faces (backquote (default ((t ,@demo-attributes)))))))
    ((leaf-convert (apply #'face-spec-set `(demo-face ((t ,@demo-attributes)))))
     '(leaf leaf-convert
        :config (custom-set-faces (backquote (demo-face ((t ,@demo-attributes)))))))))

(cort-deftest-generate leaf-convert/replace-nested :equal
  '(((with-temp-buffer
       (emacs-lisp-mode)
       (insert "(when demo\n  (setq fill-column 80)\n  (demo))\n")
       (search-backward "(setq")
       (leaf-convert-region-replace (point) (line-end-position))
       (buffer-string))
     "(when demo\n  (leaf leaf-convert\n    :setq ((fill-column . 80)))\n  (demo))\n")
    ((with-temp-buffer
       (emacs-lisp-mode)
       (insert "(when demo\n  (setq fill-column 80)\n  (demo))\n")
       (search-backward "(setq")
       (let ((current-prefix-arg '(4)))
         (leaf-convert-region-replace (line-beginning-position)
                                      (line-beginning-position 2)))
       (buffer-string))
     "(when demo\n  (setq fill-column 80)\n  (leaf leaf-convert\n    :setq ((fill-column . 80)))\n  (demo))\n")))

;; (provide 'leaf-convert-test)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; leaf-convert-test.el ends here
