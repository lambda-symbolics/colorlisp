(defpackage #:colorlisp/tests
  (:documentation "Tests for the colorlisp package.")
  (:use #:cl)
  (:export #:run-tests))

(in-package #:colorlisp/tests)

(defvar *failures* nil
  "The failed checks of the current test run, most recent first.")

(defmacro check (form &optional description)
  "Evaluate FORM and record DESCRIPTION, or FORM itself, as a failure when it returns false."
  `(unless ,form
     (push (or ,description ',form) *failures*)))

(defun segments--categories (source language)
  "Return all non-plain categories produced for SOURCE in LANGUAGE."
  (remove :plain
          (mapcar #'colorlisp:segment-category
                  (colorlisp:highlight-segments source :language language))))

(defun source--category-at (source language text)
  "Return the highlight category at the first occurrence of TEXT in SOURCE."
  (let ((position (search text source)))
    (and position
         (loop for span in (colorlisp:highlight-spans source :language language)
               when (and (<= (colorlisp:span-start span) position)
                         (< position (colorlisp:span-end span)))
                 return (colorlisp:span-category span)
               finally (return :plain)))))

(defun test-language-registry ()
  "Test explicit aliases and pathname detection."
  (dolist (case '(("file.rs" :rust)
                  ("system.asd" :common-lisp)
                  ("file.scm" :scheme)
                  ("file.clj" :clojure)
                  ("file.cljc" :clojure)
                  ("file.cljs" :clojure)
                  ("script.bb" :clojure)
                  ("file.hs" :haskell)
                  ("file.hs-boot" :haskell)
                  ("file.ml" :ocaml)
                  ("file.mli" :ocaml-interface)
                  ("file.c" :c)
                  ("file.hpp" :cpp)
                  ("file.py" :python)
                  ("file.go" :go)
                  ("file.sh" :shell)
                  ("file.toml" :toml)
                  ("file.js" :javascript)
                  ("file.ts" :typescript)
                  ("file.tsx" :tsx)
                  ("file.json" :json)
                  ("file.yml" :yaml)
                  ("file.md" :markdown)
                  ("file.html" :html)
                  ("file.css" :css)
                  ("file.nix" :nix)
                  ("file.java" :java)
                  ("file.rb" :ruby)
                  ("file.lua" :lua)))
    (check (eq (second case)
               (colorlisp:language-name
                (colorlisp:language-detect (first case))))
           (format nil "detect ~A" (first case))))
  (check (eq :shell
             (colorlisp:language-name
              (colorlisp:language-detect
               "script" :source "#!/usr/bin/env bash
echo yes
")))
         "detect shell shebang")
  (dolist (case '(("#!/usr/bin/env bb" :clojure)
                  ("#!/usr/bin/env babashka" :clojure)
                  ("#!/usr/local/bin/babashka" :clojure)
                  ("#!/bin/zsh" :shell)
                  ("#!/bin/ksh" :shell)
                  ("#!/usr/bin/env sh" :shell)
                  ("#!/usr/bin/env -S -u bash MODE=x python3.12 -u" :python)
                  ("#!/opt/bash/bin/ruby3.2" :ruby)
                  ("#!/usr/bin/env miser" :common-lisp)
                  ("#!/usr/bin/env runghc" :haskell)
                  ("#!/usr/bin/env ocaml" :ocaml)))
    (check (eq (second case)
               (colorlisp:language-name
                (colorlisp:language-detect "script" :source (first case))))
           (format nil "detect ~A shebang" (second case))))
  (dolist (line '("#!/opt/bash/bin/unknown" "#!/bin/unknown python" "#!/usr/bin/env" "#!"))
    (check (null (colorlisp:language-detect "script" :source line))
           (format nil "ignore unrecognized shebang ~A" line)))
  (dolist (case '(("clojurescript" :clojure)
                  ("hs" :haskell)
                  ("ml" :ocaml)
                  ("mli" :ocaml-interface)
                  ("ocaml_interface" :ocaml-interface)))
    (check (eq (second case)
               (colorlisp:language-name
                (colorlisp:language-find (first case))))
           (format nil "resolve ~A alias" (first case))))
  (check (null (colorlisp:language-detect "README"))
         "unknown pathname returns nil"))

(defun test-native-library ()
  "Test that packagers can materialize and locate the native library."
  (check (probe-file (colorlisp:native-library-path))
         "native library pathname exists"))

(defun test-native-include-arguments ()
  "Test the public source and header manifest against the vendored tree."
  (let ((sources  (colorlisp:native-source-pathnames))
        (includes (colorlisp:native-include-pathnames))
        (expected (merge-pathnames "vendor/tree-sitter/src/"
                                   (asdf:system-source-directory "colorlisp"))))
    (check (every #'probe-file sources) "all native translation units exist")
    (check (= (length sources) (length (remove-duplicates sources :test #'equal)))
           "each native translation unit appears once")
    (check (every #'probe-file includes) "all native header directories exist")
    (check (member expected includes :test #'equal)
           "native build includes vendored Tree-sitter source headers")))

(defun test-native-build-failure ()
  "Test build failure reporting, cleanup and preservation of an existing output."
  (let* ((root             (merge-pathnames
                            (format nil "colorlisp-build-test-~D-~D/" (get-universal-time)
                                    (random most-positive-fixnum))
                            (uiop:temporary-directory)))
         (target           (merge-pathnames "artifact" root))
         (missing-compiler (namestring (merge-pathnames "missing-compiler" root))))
    (ensure-directories-exist target)
    (unwind-protect
         (dolist (kind '(:shared :static))
           (with-open-file (stream target :direction :output :if-exists :supersede)
             (write-string "previous artifact" stream))
           (check (handler-case
                      (progn (colorlisp:native-build :output target :kind kind
                                                   :compiler missing-compiler)
                             nil)
                    (colorlisp:native-build-error () t))
                  "compiler failures signal native-build-error")
           (check (string= "previous artifact" (uiop:read-file-string target))
                  "failed builds preserve the previous output")
           (check (null (uiop:subdirectories root))
                  "failed builds remove their private object directory"))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(defun test-native-artifact-probe ()
  "Test exact-handle probes after loading a good library into global state."
  (let* ((root      (merge-pathnames
                     (format nil "colorlisp-probe-test-~D-~D/" (get-universal-time)
                             (random most-positive-fixnum))
                     (uiop:temporary-directory)))
         (source    (merge-pathnames "unrelated.c" root))
         (unrelated (merge-pathnames "unrelated.so" root))
         (library   (colorlisp:native-library-path)))
    (ensure-directories-exist source)
    (unwind-protect
         (progn
           ;; Warm the normal memoized handle and SBCL's global symbol registry.
           (colorlisp:highlight-spans "42" :language :common-lisp)
           (check (probe-file (colorlisp:native-probe library))
                  "exact native artifact passes both grammar probes")
           (with-open-file (stream source :direction :output)
             (write-line "int unrelated(void) { return 0; }" stream))
           (uiop:run-program
            (list (or (uiop:getenv "CC")
                      (if (uiop:os-windows-p) "clang" "cc"))
                  (if (uiop:os-macosx-p) "-dynamiclib" "-shared")
                  "-o" (namestring unrelated) (namestring source))
            :output *standard-output* :error-output *error-output*)
           (check (handler-case
                      (progn (colorlisp:native-probe unrelated) nil)
                    (colorlisp:highlight-error () t))
                  "a valid unrelated library cannot borrow the loaded ColorLisp API")
           (check (handler-case
                      (progn (colorlisp:native-probe
                              (merge-pathnames "missing-library" root))
                             nil)
                    (colorlisp:highlight-error () t))
                  "a missing explicit path cannot reuse the loaded library")
           (check (find :number (colorlisp:highlight-spans "42" :language :common-lisp)
                        :key    #'colorlisp:span-category)
                  "probe cleanup does not release the normal loaded handle"))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(defun test-supported-grammars ()
  "Smoke-test every bundled grammar and query."
  (dolist
      (case
       '((:common-lisp "(defun hello (name) (format t \"Hello, ~A\" name))")
         (:scheme "(define (square x) (* x x))")
         (:clojure "(ns colorlisp.core)
(defn greet [name]
  ; greeting
  (println \"Hello\" name :ok 42 true nil))")
         (:haskell "module Main where
main :: IO ()
main = putStrLn \"Hello\"
")
         (:ocaml "let greet name =
  Printf.printf \"Hello, %s!\\n\" name
")
         (:ocaml-interface "val greet : string -> unit
")
         (:rust "fn main() { let answer: i32 = 42; }")
         (:c "int main(void) { return 0; }")
         (:cpp "class Example { public: int value() const { return 1; } };")
         (:python "def greet(name):
    return f\"Hello {name}\"
")
         (:go "package main
func main() { println(42) }
")
         (:shell "#!/bin/sh
for item in one two; do echo \"$item\"; done
")
         (:toml "[package]
name = \"colorlisp\"
version = \"0.1.0\"
")
         (:javascript "function greet(name) { return `Hello ${name}`; }")
         (:typescript "interface User { name: string }
const user: User = {name: 'A'};")
         (:tsx "const node = <strong>Hello</strong>;")
         (:json "{\"name\": \"ColorLisp\", \"enabled\": true}")
         (:yaml "name: ColorLisp
enabled: true
")
         (:markdown "# ColorLisp

Use **semantic** colors.
")
         (:html "<main class=\"content\">Hello</main>")
         (:css ".content { color: green; }")
         (:nix "{ pkgs ? import <nixpkgs> {} }: pkgs.hello")
         (:java "class Main { public static void main(String[] args) {} }")
         (:ruby "def greet(name)
  puts \"Hello #{name}\"
end
")
         (:lua "local function greet(name) return \"Hello \" .. name end")))
    (handler-case
        (check (segments--categories (second case) (first case))
               (format nil "highlight ~A" (first case)))
      (error (condition)
        (push (format nil "highlight ~A signaled ~A" (first case) condition)
              *failures*)))))

(defun test-new-language-semantics ()
  "Test useful semantic distinctions in the new language queries."
  (let ((source "(ns colorlisp.core)
(defn greet [name]
  ; greeting
  (println \"Hello\" name :ok 42 true nil))"))
    (check (eq :keyword (source--category-at source :clojure "ns"))
           "Clojure namespace form is a keyword")
    (check (eq :namespace
               (source--category-at source :clojure "colorlisp.core"))
           "Clojure namespace name")
    (check (eq :keyword (source--category-at source :clojure "defn"))
           "Clojure definition form is a keyword")
    (check (eq :function (source--category-at source :clojure "greet"))
           "Clojure definition name is a function"))
  (let ((source "module Main where
main :: IO ()
main = putStrLn \"Hello\"
letter = 'x'
"))
    (check (eq :function (source--category-at source :haskell "main"))
           "Haskell main is a function")
    (check (eq :type (source--category-at source :haskell "IO"))
           "Haskell type constructor")
    (check (eq :string (source--category-at source :haskell "'x'"))
           "Haskell character literal normalizes to string"))
  (let ((implementation "let greet name = String.length name
")
        (interface      "val greet : string -> int
"))
    (check (eq :keyword
               (source--category-at implementation :ocaml "let"))
           "OCaml implementation keyword")
    (check (eq :function
               (source--category-at implementation :ocaml "greet"))
           "OCaml implementation function")
    (check (eq :keyword
               (source--category-at interface :ocaml-interface "val"))
           "OCaml interface keyword")
    (check (eq :function
               (source--category-at interface :ocaml-interface "greet"))
           "OCaml interface function")))

(defun test-semantic-output ()
  "Test semantic categories, complete coverage, and Unicode offsets."
  (let* ((source   "(defun λ-name (value) ; note
  (format t \"λ=~A\" value))")
         (segments (colorlisp:highlight-segments
                    source :language :common-lisp)))
    (check (string= source
                    (apply #'concatenate 'string
                           (mapcar #'colorlisp:segment-text segments)))
           "segments cover the original Unicode source")
    (check (member :keyword (mapcar #'colorlisp:segment-category segments))
           "Common Lisp keyword category")
    (check (member :function (mapcar #'colorlisp:segment-category segments))
           "Common Lisp function category")
    (check (member :comment (mapcar #'colorlisp:segment-category segments))
           "Common Lisp comment category")
    (check (member :string (mapcar #'colorlisp:segment-category segments))
           "Common Lisp string category"))
  (let ((segments (colorlisp:highlight-segments
                   "unrecognized" :pathname "README.unknown")))
    (check (= 1 (length segments)) "unknown source has one plain segment")
    (check (eq :plain (colorlisp:segment-category (first segments)))
           "unknown source is plain")))

(defun test-capture-normalization ()
  "Test normalization of grammar-specific capture names."
  (let ((categories
          (mapcar #'colorlisp:segment-category
                  (colorlisp:highlight-segments
                   "fn main() { 42 }" :language :rust))))
    (check (member :number categories)
           "numeric constants normalize to the number category")))

(defun test-capture-sequence ()
  "Check coverage and order across many distinct native matches."
  (let* ((count  1024)
         (source (format nil "[~{~A~^,~}]" (make-list count :initial-element 1)))
         (spans  (colorlisp:highlight-spans source :language :json)))
    (check (and (= count (length spans))
                (loop for span in spans
                      for offset from 1 by 2
                      always (and (eq :number (colorlisp:span-category span))
                                  (= offset (colorlisp:span-start span))
                                  (= (1+ offset) (colorlisp:span-end span)))))
           "each array element has one number span at its original offset")))

(defun test-repeated-predicates ()
  "Exercise successful and failed regex predicates across repeated Python calls."
  (let* ((source (format nil "print(foo())~%print(foo())"))
         (spans  (colorlisp:highlight-spans source :language :python)))
    (check (equal (mapcar #'colorlisp:span-capture spans)
                  '("function.builtin" "function" "function.builtin" "function"))
           "only print matches the builtin function predicate")))

(defun test-query-cache ()
  "Test that sessions share compiled queries and keep independent captures."
  (let ((source (babel:string-to-octets "fn main() { 42 }"))
        (short  (babel:string-to-octets "fn f() { 1 }"))
        (query  (babel:string-to-octets "(integer_literal) @first"))
        (other  (babel:string-to-octets "(integer_literal) @other")))
    (flet ((capture (session)
             (cffi:with-foreign-objects ((pattern :uint32) (count :uint32))
               (when (colorlisp::colorlisp--session-next-match session pattern count)
                 (first (colorlisp::colorlisp--current-match-captures
                         session (cffi:mem-ref pattern :uint32)
                         (cffi:mem-ref count :uint32)))))))
      (colorlisp::with-colorlisp-session (outer "rust" source query)
        (let ((same (copy-seq query)))
          (colorlisp::with-colorlisp-session (inner "rust" short same)
            (cffi:with-foreign-object (length :uint32)
              (check (cffi:pointer-eq
                      (colorlisp::colorlisp--session-capture-name outer 0 length)
                      (colorlisp::colorlisp--session-capture-name inner 0 length))
                     "sessions reuse a compiled query for equal query bytes"))
            (let ((result (capture inner)))
              (check (and result
                          (= 9 (colorlisp::raw-capture-start-byte result))
                          (= 10 (colorlisp::raw-capture-end-byte result)))
                     "the inner session has its own source offsets"))))
        (colorlisp::with-colorlisp-session (changed "rust" source other)
          (check (string= "other" (colorlisp::colorlisp--capture-name changed 0))
                 "equal-length query bytes can name different captures"))
        (let ((result (capture outer)))
          (check (and result
                      (= 12 (colorlisp::raw-capture-start-byte result))
                      (= 14 (colorlisp::raw-capture-end-byte result))
                      (string= "first" (colorlisp::raw-capture-capture-name result)))
                 "the first session still works after the other sessions end"))))
    (check (handler-case
               (colorlisp::with-colorlisp-session (wrong "json" short query)
                 (cffi:null-pointer-p wrong))
             (colorlisp:query-error (condition)
               (and (eq :node-type (colorlisp:query-error-type condition))
                    (= 1 (colorlisp:query-error-offset condition)))))
           "the Rust query still fails to compile for JSON")))

(defun run-tests ()
  "Run the complete ColorLisp test suite and return true on success."
  (setf *failures* nil)
  (test-native-library)
  (test-native-include-arguments)
  (test-native-build-failure)
  (test-native-artifact-probe)
  (test-language-registry)
  (test-supported-grammars)
  (test-new-language-semantics)
  (test-semantic-output)
  (test-capture-normalization)
  (test-capture-sequence)
  (test-repeated-predicates)
  (test-query-cache)
  (if *failures*
      (progn
        (format *error-output* "~&ColorLisp failures:~%")
        (dolist (failure (nreverse *failures*))
          (format *error-output* "  ~A~%" failure))
        nil)
      (progn
        (format t "~&ColorLisp tests passed.~%")
        t)))
