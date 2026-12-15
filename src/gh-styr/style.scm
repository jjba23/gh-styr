;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The two things a terminal has to be asked before output can be pretty:
;; whether it will read colour, and whether it will read Unicode glyphs.
;;
;; Both are parameters with the answer already worked out from the
;; environment, so a test or a caller can say otherwise and a pipe gets plain
;; text: colour only when the port is a terminal, `NO_COLOR' is unset and
;; `TERM' is not `dumb', and a glyph only when the port is encoded UTF-8.  The
;; fallback is ASCII rather than an error, because a screen that cannot show a
;; tick mark should still show the answer.

;;; Code:

(define-module (gh-styr style)
  #:declarative? #t
  #:use-module (srfi srfi-13)
  #:export (color? unicode?
                   paint
                   bold dim
                   red green yellow blue magenta cyan
                   glyph))

;; The byte that opens an ANSI escape sequence.
(define escape
  (string (integer->char 27)))

(define (tty? port)
  "Return #t when PORT is a terminal, and #f when it cannot be asked."
  (catch #t
    (lambda ()
      (isatty? port))
    (lambda arguments #f)))

(define (colour-wanted?)
  "Return #t when the current output port asks for colour."
  (let ((term (or (getenv "TERM") "")))
    (and (tty? (current-output-port))
         (not (getenv "NO_COLOR"))
         (not (string=? term "dumb")))))

(define (utf8-wanted?)
  "Return #t when the current output port is encoded UTF-8."
  (let ((encoding (catch #t
                    (lambda ()
                      (port-encoding (current-output-port)))
                    (lambda arguments #f))))
    (and encoding
         (string-contains (string-downcase encoding) "utf") #t)))

;; Colour, off unless the terminal asked for it.
(define color?
  (make-parameter (colour-wanted?)))

;; Unicode glyphs, on only when the port can carry them.
(define unicode?
  (make-parameter (utf8-wanted?)))

;;; PAINTING

(define (paint code text)
  "Return TEXT wrapped in the ANSI sequence CODE, or TEXT when colour is off."
  (if (color?)
      (string-append escape "[" code "m" text escape "[0m")
      text))

(define (bold text)
  "Return TEXT in bold."
  (paint "1" text))

(define (dim text)
  "Return TEXT dimmed."
  (paint "2" text))

(define (red text)
  "Return TEXT in red."
  (paint "31" text))

(define (green text)
  "Return TEXT in green."
  (paint "32" text))

(define (yellow text)
  "Return TEXT in yellow."
  (paint "33" text))

(define (blue text)
  "Return TEXT in blue."
  (paint "34" text))

(define (magenta text)
  "Return TEXT in magenta."
  (paint "35" text))

(define (cyan text)
  "Return TEXT in cyan."
  (paint "36" text))

;;; GLYPHS

(define glyphs
  '((ok . ("✓" . "ok"))
    (dot . ("●" . "*"))
    (idle . ("·" . "-"))
    (arrow . ("→" . "->"))
    (rule . ("─" . "-"))
    (sep . ("·" . "|"))
    (cross . ("✗" . "x"))))

(define (glyph name)
  "Return the glyph NAME as this terminal can show it.

A glyph the table does not know is returned as its name, so a caller never
prints nothing for a mark it asked for."
  (let ((entry (assoc-ref glyphs name)))
    (if (not entry)
        (symbol->string name)
        (if (unicode?) (car entry) (cdr entry)))))
