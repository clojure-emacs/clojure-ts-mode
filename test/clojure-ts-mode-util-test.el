;;; clojure-ts-mode-util-test.el --- Clojure TS Mode: util test suite  -*- lexical-binding: t; -*-

;; Copyright © 2022-2025 Danny Freeman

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

;; The unit test suite of Clojure TS Mode

;;; Code:

(require 'clojure-ts-mode)
(require 'buttercup)
(require 'test-helper "test/test-helper")

(describe "clojure-ts-mode-version"
  (it "should not be nil"
    (expect clojure-ts-mode-version)))

(defvar clojure-ts-cache-project)

(let ((project-dir "/home/user/projects/my-project/")
      (clj-file-path "/home/user/projects/my-project/src/clj/my_project/my_ns/my_file.clj")
      (project-relative-clj-file-path "src/clj/my_project/my_ns/my_file.clj")
      (clj-file-ns "my-project.my-ns.my-file")
      (clojure-ts-cache-project nil))

  (describe "clojure-ts-project-root-path"
    (it "nbb subdir"
      (with-temp-dir temp-dir
        (let* ((bb-edn (expand-file-name "nbb.edn" temp-dir))
               (bb-edn-src (expand-file-name "src" temp-dir)))
          (write-region "{}" nil bb-edn)
          (make-directory bb-edn-src)
          (expect (expand-file-name (clojure-ts-project-dir bb-edn-src))
                  :to-equal (file-name-as-directory temp-dir)))))

    (it "returns nil outside of a project"
      (with-temp-dir temp-dir
        (expect (clojure-ts-project-root-path temp-dir) :to-be nil)))

    ;; `project-try-vc' caches what it finds per directory: only a
    ;; project before Emacs 31, the lack of one as well since.
    (it "finds the build file after another project lookup found nothing"
      (with-temp-dir temp-dir
        (let ((src (expand-file-name "src/" temp-dir)))
          (write-region "{}" nil (expand-file-name "bb.edn" temp-dir))
          (make-directory src)
          (expect (project-current nil src) :to-be nil)
          (expect (clojure-ts-project-root-path src)
                  :to-equal (file-name-as-directory temp-dir)))))

    (it "finds the build file inside a repository, whose root other lookups keep"
      (with-temp-dir temp-dir
        (let* ((repo (file-name-as-directory temp-dir))
               (clj (expand-file-name "clj/" repo))
               (src (expand-file-name "src/" clj)))
          ;; An empty .git directory is enough for `project-try-vc'.
          (make-directory (expand-file-name ".git" repo))
          (make-directory src t)
          (write-region "{}" nil (expand-file-name "deps.edn" clj))
          ;; `project-root' abbreviates a root under the home directory.
          (expect (expand-file-name (project-root (project-current nil src)))
                  :to-equal repo)
          (expect (clojure-ts-project-root-path src) :to-equal clj)
          (expect (expand-file-name (project-root (project-current nil src)))
                  :to-equal repo))))

    (it "returns the repository when it is nearer than the build file"
      (with-temp-dir temp-dir
        (let* ((repo (expand-file-name "repo/" temp-dir))
               (src (expand-file-name "src/" repo)))
          (write-region "{}" nil (expand-file-name "deps.edn" temp-dir))
          (make-directory (expand-file-name ".git" repo) t)
          (make-directory src)
          (expect (clojure-ts-project-root-path src) :to-equal repo)))))

  (describe "clojure-ts-project-relative-path"
    (it "returns the path relative to the project root"
      (spy-on 'clojure-ts-project-dir :and-return-value project-dir)
      (expect (clojure-ts-project-relative-path clj-file-path)
              :to-equal project-relative-clj-file-path)))

  (describe "clojure-ts-expected-ns"
    (it "should return the namespace matching a path"
      (spy-on 'clojure-ts-project-relative-path
              :and-return-value project-relative-clj-file-path)
      (expect (clojure-ts-expected-ns clj-file-path)
              :to-equal clj-file-ns))

    (it "should return the namespace even without a path"
      (spy-on 'clojure-ts-project-relative-path
              :and-return-value project-relative-clj-file-path)
      (expect (let ((buffer-file-name clj-file-path))
                (clojure-ts-expected-ns))
              :to-equal clj-file-ns))))

(describe "clojure-ts-find-ns"
  (it "should find common namespace declarations"
    (with-clojure-ts-buffer "(ns foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "(ns
    foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "(ns foo.baz)"
      (expect (clojure-ts-find-ns) :to-equal "foo.baz"))
    (with-clojure-ts-buffer "(ns ^:bar foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "(ns ^:bar ^:baz foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo")))

  (it "should find namespaces with spaces before ns form"
    (with-clojure-ts-buffer "  (ns foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo")))

  (it "should skip namespaces within any comment forms"
    (with-clojure-ts-buffer "(comment
      (ns foo))"
      (expect (clojure-ts-find-ns) :to-equal nil))
    (with-clojure-ts-buffer " (ns foo)
     (comment
      (ns bar))"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer " (comment
      (ns foo))
     (ns bar)
    (comment
      (ns baz))"
      (expect (clojure-ts-find-ns) :to-equal "bar")))

  (it "should find namespace declarations with nested metadata and docstrings"
    (with-clojure-ts-buffer "(ns ^{:bar true} foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "(ns #^{:bar true} foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "(ns #^{:fail {}} foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "(ns ^{:fail2 {}} foo.baz)"
      (expect (clojure-ts-find-ns) :to-equal "foo.baz"))
    (with-clojure-ts-buffer "(ns ^{} foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "(ns ^{:skip-wiki true}
      aleph.netty)"
      (expect (clojure-ts-find-ns) :to-equal "aleph.netty"))
    (with-clojure-ts-buffer "(ns ^{:foo {:bar :baz} :fake (ns in.meta)} foo
  \"docstring
(ns misleading)\")"
      (expect (clojure-ts-find-ns) :to-equal "foo")))

  (it "should support non-alphanumeric characters"
    (with-clojure-ts-buffer "(ns foo+)"
      (expect (clojure-ts-find-ns) :to-equal "foo+"))
    (with-clojure-ts-buffer "(ns bar**baz$-_quux)"
      (expect (clojure-ts-find-ns) :to-equal "bar**baz$-_quux"))
    (with-clojure-ts-buffer "(ns aoc-2019.puzzles.day14)"
      (expect (clojure-ts-find-ns) :to-equal "aoc-2019.puzzles.day14")))

  (it "should support in-ns forms"
    (with-clojure-ts-buffer "(in-ns 'bar.baz)"
      (expect (clojure-ts-find-ns) :to-equal "bar.baz")))

  (it "should take the first ns instead of closest unlike clojure-mode"
    (with-clojure-ts-buffer " (ns foo1)

(ns foo2)"
      (expect (clojure-ts-find-ns) :to-equal "foo1"))
    (with-clojure-ts-buffer-point " (in-ns foo1)
(ns 'foo2)
(in-ns 'foo3)
|
(ns foo4)"
      (expect (clojure-ts-find-ns) :to-equal "foo3"))
    (with-clojure-ts-buffer "(ns foo)
(ns-unmap *ns* 'map)
(ns.misleading 1 2 3)"
      (expect (clojure-ts-find-ns) :to-equal "foo")))

  (it "should skip leading garbage"
    (with-clojure-ts-buffer " (ns foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "1(ns foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "1 (ns foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "1
(ns foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "[1]
(ns foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "[1] (ns foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "[1](ns foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "(ns)(ns foo)"
      (expect (clojure-ts-find-ns) :to-equal "foo"))
    (with-clojure-ts-buffer "(ns 'foo)(ns bar)"
      (expect (clojure-ts-find-ns) :to-equal "bar"))))

(describe "clojure-ts-update-ns"
  (when-refactoring-it "should replace the name in the ns form"
    "(ns old.name)\n(defn foo [] \"bar\")"
    "(ns new.name)\n(defn foo [] \"bar\")"

    (setq-local clojure-ts-expected-ns-function (lambda () "new.name"))
    (clojure-ts-update-ns))

  (when-refactoring-it "should replace the name in the ns form when the ns is cached"
    "(ns old.name)\n(defn foo [] \"bar\")"
    "(ns new.name)\n(defn foo [] \"bar\")"

    (setq-local clojure-ts-cache-ns t)
    (setq-local clojure-ts-expected-ns-function (lambda () "new.name"))
    (clojure-ts-find-ns)
    ;; Leave match data around that has nothing to do with the ns form.
    (goto-char (point-min))
    (search-forward "bar")
    (clojure-ts-update-ns)
    (expect (clojure-ts-find-ns) :to-equal "new.name")))
