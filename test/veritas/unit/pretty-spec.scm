;; gh-styr --- test: veritas/unit/pretty-spec
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (veritas unit pretty-spec)
  #:use-module (gh-styr plan)
  #:use-module (gh-styr pretty)
  #:use-module (gh-styr settings)
  #:use-module (gh-styr style)
  #:use-module (gh-styr version)
  #:use-module (srfi srfi-13)
  #:use-module (veritas all))

;;; CONSTANTS

(define ESC
  (string (integer->char 27)))

;; Two changes of different key lengths, so the key column has to align.
(define CHANGES
  (plan-changes (expand-settings '((has-wiki? . #f)
                                   (topics "guile")))
                '(("has_wiki" . #t))
                '()))

;;; HELPERS

(define (plain thunk)
  "Call THUNK with colour and Unicode switched off, as a pipe would see it."
  (parameterize ((color? #f)
                 (unicode? #f))
    (thunk)))

;;; SUITES

(define banner-suite
  (suite "The line a run opens with"
         (test "the banner names the program, its version and the command"
               (let ((text (plain (lambda ()
                                    (banner "plan")))))
                 (assert-contains #:expect text
                                  #:got "gh-styr")
                 (assert-contains #:expect text
                                  #:got gh-styr-version)
                 (assert-contains #:expect text
                                  #:got "plan")))))

(define block-suite
  (suite "What one repository reads like"
         (test "a repository with no change says so in one line"
               (let ((text (plain (lambda ()
                                    (plan-block "jjba23/gh-styr"
                                                '())))))
                 (assert-contains #:expect text
                                  #:got "jjba23/gh-styr")
                 (assert-contains #:expect text
                                  #:got "no drift")
                 (assert-equal #:expect 1
                               #:got (length (string-split (string-trim-right text)
                                                           #\newline))
                               #:name "one line, so sixty repositories read as sixty lines")))
         (test "each change is a line with both values and the arrow"
               (let ((text (plain (lambda ()
                                    (plan-block "jjba23/gh-styr"
                                                CHANGES)))))
                 (assert-contains #:expect text
                                  #:got "2 changes")
                 (assert-contains #:expect text
                                  #:got "#t -> #f")
                 (assert-contains #:expect text
                                  #:got "(\"guile\")")
                 (assert-contains #:expect text
                  #:got "has-wiki?  #t -> #f"
                  #:name "the key column is padded to the longest key")
                 (assert-contains #:expect text
                                  #:got "topics     () -> (\"guile\")")))
         (test "one change is written as one, not as ones"
               (let ((text (plain (lambda ()
                                    (plan-block "jjba23/gh-styr"
                                                (list (car CHANGES)))))))
                 (assert-contains #:expect text
                                  #:got "1 change")
                 (assert-false (string-contains text "1 changes"))))
         (test "apply says what was sent"
               (let ((text (plain (lambda ()
                                    (apply-block "jjba23/gh-styr"
                                                 CHANGES)))))
                 (assert-contains #:expect text
                                  #:got "applied (2 changes)")
                 (assert-contains #:expect text
                                  #:got "has-wiki?")))))

(define summary-suite
  (suite "The line a run ends with"
         (test "a plan summary counts repositories, changes and drift"
               (let ((text (plain (lambda ()
                                    (plan-summary 2 2 1)))))
                 (assert-contains #:expect text
                                  #:got "2 repositories")
                 (assert-contains #:expect text
                                  #:got "2 changes")
                 (assert-contains #:expect text
                                  #:got "1 drifting")))
         (test "a summary of one is singular"
               (let ((text (plain (lambda ()
                                    (plan-summary 1 1 1)))))
                 (assert-contains #:expect text
                                  #:got "1 repository")
                 (assert-contains #:expect text
                                  #:got "1 change")))
         (test "an apply summary counts what changed"
               (let ((text (plain (lambda ()
                                    (apply-summary 2 1)))))
                 (assert-contains #:expect text
                                  #:got "2 repositories")
                 (assert-contains #:expect text
                                  #:got "1 changed")))
         (test "a fetch summary names the file it wrote"
               (let ((text (plain (lambda ()
                                    (fetch-summary 42 "/tmp/out.scm")))))
                 (assert-contains #:expect text
                                  #:got "42 repositories written to")
                 (assert-contains #:expect text
                                  #:got "/tmp/out.scm")
                 (assert-contains #:expect (plain (lambda ()
                                                    (fetch-summary 1 "x")))
                                  #:got "1 repository written to")))
         (test "a failure is one marked line"
               (let ((text (plain (lambda ()
                                    (failure "gh-styr: no such file")))))
                 (assert-contains #:expect text
                                  #:got "no such file")))))

(define decoration-suite
  (suite "Decoration follows the terminal"
         (test "colour is used when the terminal asks for it"
               (parameterize ((color? #t)
                              (unicode? #f))
                 (assert-contains #:expect (plan-block "jjba23/gh-styr"
                                                       CHANGES)
                                  #:got ESC)))
         (test "the arrow is Unicode on a UTF-8 terminal"
               (parameterize ((color? #f)
                              (unicode? #t))
                 (let ((text (plan-block "jjba23/gh-styr" CHANGES)))
                   (assert-contains #:expect text
                                    #:got "→")
                   (assert-false (string-contains text "->")))))))

(define (spec)
  (veritas-run banner-suite block-suite summary-suite decoration-suite))
