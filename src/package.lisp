(defpackage #:colorlisp
  (:documentation "Highlight source text with Tree-sitter grammars, returning
semantic spans and/or segments.")
  (:use #:cl)
  (:export
   #:colorlisp-error
   #:highlight-error
   #:language
   #:language-aliases
   #:language-detect
   #:language-extensions
   #:language-find
   #:language-name
   #:language-names
   #:native-build
   #:native-source-pathnames
   #:native-include-pathnames
   #:native-validate-windows-image
   #:native-probe
   #:native-build-error
   #:native-ensure-loaded
   #:native-library-path
   #:query-error
   #:query-error-language
   #:query-error-offset
   #:query-error-type
   #:segment
   #:segment-category
   #:segment-end
   #:segment-start
   #:segment-text
   #:highlight-segments
   #:highlight-spans
   #:span
   #:span-capture
   #:span-category
   #:span-end
   #:span-start
   #:unsupported-language
   #:unsupported-language-designator))

(in-package #:colorlisp)
