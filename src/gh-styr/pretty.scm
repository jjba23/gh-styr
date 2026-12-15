;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; How a run looks on a terminal: a banner, one block per repository with the
;; keys aligned and the old and new values coloured, and a summary line with
;; the numbers.
;;
;; Every procedure here returns a string and writes nothing, so a caller can
;; pipe it somewhere else, a test can compare it without a terminal, and the
;; colour and glyphs are whatever `(gh-styr style)' says the port will read.

;;; Code:

(define-module (gh-styr pretty)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (gh-styr plan)
  #:use-module (gh-styr style)
  #:use-module (gh-styr version)
  #:export (banner
                   plan-block
                   apply-block
                   plan-summary
                   apply-summary
                   fetch-summary
                   failure
                   exception-text))

;; The width of the rule under the banner.
(define rule-width
  52)

(define (plural count singular plural)
  "Return COUNT followed by SINGULAR when it is one and PLURAL otherwise."
  (format #f "~a ~a" count
          (if (= count 1) singular plural)))

(define (joined parts)
  "Return PARTS joined by the separator glyph, dimmed."
  (string-join parts (string-append " " (dim (glyph 'sep)) " ")))

(define (counted n hot cool)
  "Return N as text, in HOT when it is not zero and COOL when it is."
  ((if (> n 0) hot cool) (number->string n)))

;;; THE BANNER

(define (banner command)
  "Return the line a run opens with: the program, version and COMMAND."
  (string-append (format #f "~a ~a ~a ~a~%"
                         (bold (cyan "gh-styr"))
                         (dim gh-styr-version)
                         (dim (glyph 'sep))
                         (bold command))
                 (dim (make-string rule-width
                                   (string-ref (glyph 'rule) 0)))
                 "\n"))

;;; ONE REPOSITORY

(define (no-drift name)
  "Return the one line NAME reads as when nothing differed."
  (format #f "  ~a  ~a ~a~%" (bold (cyan name)) (green (glyph 'ok))
          (dim "no drift")))

(define (change-lines changes)
  "Return the lines showing CHANGES, every key padded to the longest one."
  (let* ((keys (map (lambda (change)
                      (symbol->string (change-key change))) changes))
         (width (apply max (map string-length keys))))
    (apply string-append
           (map (lambda (change key)
                  (format #f "    ~a  ~a ~a ~a~%"
                          (bold (string-pad-right key width))
                          (red (shown (change-from change)))
                          (dim (glyph 'arrow))
                          (green (shown (change-to change)))))
                changes keys))))

(define (plan-block name changes)
  "Return what a plan says about NAME, given the CHANGES it needs."
  (if (null? changes)
      (no-drift name)
      (string-append (format #f "  ~a  ~a ~a~%" (bold (cyan name))
                             (yellow (glyph 'dot))
                             (yellow (plural (length changes) "change"
                                             "changes")))
                     (change-lines changes))))

(define (apply-block name changes)
  "Return what an apply says about NAME, given the CHANGES it sent."
  (if (null? changes)
      (no-drift name)
      (string-append (format #f "  ~a  ~a ~a~%" (bold (cyan name))
                             (green (glyph 'ok))
                             (dim (format #f "applied (~a)"
                                          (plural (length changes) "change"
                                                  "changes"))))
                     (change-lines changes))))

;;; THE SUMMARY

(define (plan-summary total changes drifting)
  "Return the line a plan ends with: repositories, changes, drifting ones."
  (string-append "  "
                 (joined (list (format #f "~a ~a"
                                       (bold (number->string total))
                                       (if (= total 1) "repository"
                                           "repositories"))
                               (format #f "~a ~a" (counted changes yellow green)
                                       (if (= changes 1) "change" "changes"))
                               (format #f "~a drifting"
                                       (counted drifting red green))))
                 "\n"))

(define (apply-summary total changed)
  "Return the line an apply ends with: repositories and those it changed."
  (string-append "  "
                 (joined (list (format #f "~a ~a"
                                       (bold (number->string total))
                                       (if (= total 1) "repository"
                                           "repositories"))
                               (format #f "~a changed"
                                       (counted changed green dim))))
                 "\n"))

(define (fetch-summary count path)
  "Return the line a fetch ends with: how many repositories reached PATH."
  (format #f "  ~a ~a written to ~a~%" (green (glyph 'ok))
          (bold (plural count "repository" "repositories")) (bold path)))

(define (failure message)
  "Return MESSAGE as one marked line a person reads instead of a backtrace."
  (format #f "  ~a ~a~%" (red (glyph 'cross)) (red message)))

(define (exception-text key args)
  "Return the sentence an exception carried, without its stack."
  (string-trim-right (call-with-output-string
                      (lambda (port)
                        (print-exception port #f key args)))))
