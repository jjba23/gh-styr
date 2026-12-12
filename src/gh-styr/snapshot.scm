;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; What the forge says, written back as the file that would say it: `gh-styr
;; fetch' reads every repository the token can see and this module turns those
;; answers into a configuration.
;;
;; A snapshot states every setting gh-styr manages, for every repository, so
;; nothing is managed by a default a reader cannot see.  Every value travels
;; back the way `decode-setting' reads it, which is what makes the plan over a
;; freshly fetched file empty: the file says exactly what the forge holds.
;;
;; Two values are not written down.  A topic list is left to `declaration',
;; which appends it, because it comes from an endpoint of its own; and an enum
;; spelling GitHub has grown since this version read the table is dropped,
;; because a file stating it would be refused when it was loaded.

;;; Code:

(define-module (gh-styr snapshot)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (gh-styr settings)
  #:export (captured-settings declaration declaration-text snapshot-text))

;;; WHAT A LIVE ANSWER BECOMES

(define (writable? setting value)
  "Return #t when a configuration could state VALUE for SETTING."
  (case (setting-kind setting)
    ((squash-title)
     (and (assoc value squash-merge-commit-titles) #t))
    ((merge-message)
     (and (assoc value merge-commit-messages) #t))
    (else #t)))

(define (captured-settings live)
  "Return the settings LIVE reports, as `(KEY . VALUE)' pairs in plan order.

LIVE is the answer `GET /repos/OWNER/NAME' gave, and the pairs are the ones
`expand-settings' would have made of a file that declared them."
  (fold-right (lambda (setting result)
                (let ((value (decode-setting setting live)))
                  (if (and (not (eq? (setting-kind setting)
                                     'topics))
                           (writable? setting value))
                      (cons (cons (setting-key setting) value) result) result)))
              '() settings))

(define (declaration name live topics)
  "Return the declaration of NAME: what LIVE reports, then its TOPICS."
  (cons name
        (append (captured-settings live)
                (list (cons 'topics
                            (or topics
                                '()))))))

;;; WHAT A DECLARATION BECOMES

(define (written value)
  "Return VALUE as a file writes it, quoting what a reader would evaluate.

A keyword value is Scheme: `#:topics (\"guile\")' would call the list, so a
list and the symbol an enum decodes to are both written with a quote."
  (if (or (symbol? value)
          (list? value))
      (format #f "'~s" value)
      (format #f "~s" value)))

(define (declaration-text declaration)
  "Return the `repository' form for DECLARATION, a `(NAME . SETTINGS)' pair."
  (string-append (format #f "(repository ~s"
                         (car declaration))
                 (apply string-append
                        (map (lambda (pair)
                               (format #f "~%            #:~a ~a"
                                       (car pair)
                                       (written (cdr pair))))
                             (cdr declaration))) ")"))

(define (indented text)
  "Return TEXT with every line indented one space, the way a form in `repos!' sits."
  (string-join (map (lambda (line)
                      (string-append " " line))
                    (string-split (string-trim-right text) #\newline)) "\n"))

(define header
  ";; gh-styr --- every repository this account can see, as a configuration
;;
;; Written by `gh-styr fetch' from what GitHub reports: every setting this
;; program manages, of every repository the token can see, public and private.
;;
;; A key written here is managed, so `gh-styr plan' over this file reports no
;; drift and `gh-styr apply' sends nothing; a key deleted from it is a key left
;; as it is on the forge; and `gh-styr fetch' writes the file again from what
;; the forge says.

")

(define (snapshot-text declarations)
  "Return the configuration DECLARATIONS make, as `fetch' writes it."
  (string-append header "(use-modules (gh-styr config))\n\n(repos!\n"
                 (string-join (map (lambda (declaration)
                                     (indented (declaration-text declaration)))
                                   declarations) "\n") ")\n"))
