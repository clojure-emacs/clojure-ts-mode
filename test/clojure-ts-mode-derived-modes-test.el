;;; clojure-ts-mode-derived-modes-test.el --- Clojure TS Mode: derived modes test suite  -*- lexical-binding: t; -*-

;; Copyright © 2026 Bozhidar Batsov

;; This file is not part of GNU Emacs.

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

;; Tests for the modes derived from `clojure-ts-mode', and for the way they
;; borrow the settings of the modes for their embedded languages.

;;; Code:

(require 'clojure-ts-mode)
(require 'buttercup)

(defvar clojure-ts-test--harvested-install-setting nil
  "The value of `treesit-auto-install-grammar' the harvested mode saw.")

(defvar clojure-ts-test--harvested-mode-fails t
  "Whether the harvested mode fails to load a grammar.")

(define-derived-mode clojure-ts-test-harvested-mode prog-mode "Harvested"
  "Stand-in for `js-ts-mode' on Emacs 31 without the jsdoc grammar.
It sets up its font-lock rules, one of them for a grammar that isn't
installed, and then fails to load that grammar."
  (setq clojure-ts-test--harvested-install-setting
        (bound-and-true-p treesit-auto-install-grammar))
  (setq-local treesit-font-lock-settings
              (list (list '((sym_lit) @font-lock-keyword-face)
                          t 'symbol nil nil 'clojure)
                    (list '((tag) @font-lock-doc-face)
                          t 'tag nil nil 'clojure-ts-test-missing)))
  (when clojure-ts-test--harvested-mode-fails
    (signal 'treesit-load-language-error '(not-found "clojure-ts-test-missing"))))

(describe "clojure-ts--harvest-treesit-configs"
  (before-all
    (unless (treesit-language-available-p 'clojure)
      (signal 'buttercup-pending "tree-sitter Clojure grammar is not available")))

  (it "doesn't let the mode install grammars"
    (clojure-ts--harvest-treesit-configs 'clojure-ts-test-harvested-mode)
    (expect clojure-ts-test--harvested-install-setting :to-be 'never))

  (it "doesn't run the mode's hooks"
    (let ((clojure-ts-test--harvested-mode-fails nil)
          (hook-ran nil))
      (let ((clojure-ts-test-harvested-mode-hook (list (lambda () (setq hook-ran t))))
            (prog-mode-hook (list (lambda () (setq hook-ran t)))))
        (clojure-ts--harvest-treesit-configs 'clojure-ts-test-harvested-mode))
      (expect hook-ran :to-be nil)))

  (it "keeps the settings of a mode that fails to load a grammar"
    (expect (plist-get (clojure-ts--harvest-treesit-configs
                        'clojure-ts-test-harvested-mode)
                       :font-lock)
            :not :to-be nil))

  (it "leaves out the font-lock rules for missing grammars"
    (assume (fboundp 'treesit-font-lock-setting-language)
            "Font-lock rules carry their language only on Emacs 31+")
    (expect (mapcar #'treesit-font-lock-setting-language
                    (plist-get (clojure-ts--harvest-treesit-configs
                                'clojure-ts-test-harvested-mode)
                               :font-lock))
            :to-equal '(clojure))))

(describe "clojure-ts-clojurescript-mode"
  (before-all
    (unless (treesit-language-available-p 'clojure)
      (signal 'buttercup-pending "tree-sitter Clojure grammar is not available")))

  (before-each
    ;; Take the path that embeds the JavaScript parser, which reruns the
    ;; tree-sitter setup, even where its grammar isn't installed.
    (let ((ready-p (symbol-function 'treesit-ready-p)))
      (spy-on 'treesit-ready-p :and-call-fake
              (lambda (language &rest args)
                (or (eq language 'javascript)
                    (apply ready-p language args))))))

  (it "aligns forms on indent-region when asked to"
    (let ((clojure-ts-align-forms-automatically t))
      (with-temp-buffer
        (insert "(def my-map\n  {:a-key 1\n   :other-key 2})")
        (clojure-ts-clojurescript-mode)
        (indent-region (point-min) (point-max))
        (expect (buffer-string)
                :to-equal "(def my-map\n  {:a-key     1\n   :other-key 2})")))))

(describe "auto-mode-alist"
  ;; With `clojure-mode' installed its entries are remapped instead.
  (unless (featurep 'clojure-mode)
    (it "opens the source files of the Clojure dialects in their modes"
      (dolist (entry '(("core.clj" . clojure-ts-mode)
                       ("core.cljr" . clojure-ts-mode)
                       ("core.cljs" . clojure-ts-clojurescript-mode)
                       ("core.cljc" . clojure-ts-clojurec-mode)
                       ("core.cljd" . clojure-ts-clojuredart-mode)))
        (expect (assoc-default (car entry) auto-mode-alist #'string-match-p)
                :to-be (cdr entry))))))

;;; clojure-ts-mode-derived-modes-test.el ends here
