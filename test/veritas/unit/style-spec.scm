;; gh-styr --- test: veritas/unit/style-spec
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (veritas unit style-spec)
  #:use-module (gh-styr style)
  #:use-module (veritas all))

;;; CONSTANTS

;; The byte that opens an ANSI escape sequence, spelled without depending on
;; how this reader treats a `\x1b' escape in a string literal.
(define ESC
  (string (integer->char 27)))

;;; SUITES

(define colour-suite
  (suite "Colour on a terminal"
         (test "colour off leaves the text exactly as it was"
               (parameterize ((color? #f))
                 (assert-equal #:expect "plain"
                               #:got (red "plain"))))
         (test "colour wraps the text in the code and a reset"
               (parameterize ((color? #t))
                 (assert-equal #:expect (string-append ESC "[31mred" ESC "[0m")
                               #:got (red "red"))))
         (test "every helper has its own code"
               (parameterize ((color? #t))
                 (assert-equal #:expect (string-append ESC "[1mbold" ESC "[0m")
                               #:got (bold "bold"))
                 (assert-equal #:expect (string-append ESC "[2mdim" ESC "[0m")
                               #:got (dim "dim"))
                 (assert-equal #:expect (string-append ESC "[36mcyan" ESC "[0m")
                               #:got (cyan "cyan"))
                 (assert-equal #:expect (string-append ESC "[32mgreen" ESC "[0m")
                               #:got (green "green"))))
         (test "paint takes a code of its own"
               (parameterize ((color? #t))
                 (assert-equal #:expect (string-append ESC "[33myellow" ESC "[0m")
                               #:got (paint "33" "yellow"))))))

(define glyph-suite
  (suite "Glyphs a terminal can read"
         (test "a terminal that is not UTF-8 gets ASCII"
               (parameterize ((unicode? #f))
                 (assert-equal #:expect "->"
                               #:got (glyph 'arrow))
                 (assert-equal #:expect "ok"
                               #:got (glyph 'ok))))
         (test "a UTF-8 terminal gets the pretty glyph"
               (parameterize ((unicode? #t))
                 (assert-equal #:expect "→"
                               #:got (glyph 'arrow))
                 (assert-equal #:expect "✓"
                               #:got (glyph 'ok))))))

(define (spec)
  (veritas-run colour-suite glyph-suite))
