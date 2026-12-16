;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The analysis a repository runs that GitHub keeps on an endpoint of its own:
;; CodeQL through the code scanning default setup, and AI Scan through the
;; two switches of its endpoint.
;;
;; They are not repository settings -- no `PATCH /repos/OWNER/NAME' carries
;; them -- so they are not rows of `(gh-styr settings)'.  They are three
;; booleans, and the table below says for each one which endpoint it lives on,
;; which field it is there, and the two words that field takes when the switch
;; is on and when it is off.
;;
;; The default setup's word for "off" is `not-configured' and AI Scan's is
;; `disabled', which is why the words are read off the table rather than
;; assembled from the boolean.

;;; Code:

(define-module (gh-styr scanning)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:export (scanning-key? check-scanning scanning-answer scanning-endpoint
                          scanning-write))

;; One switch: the key a file writes, the endpoint it lives on, the field the
;; endpoint answers with, and the word that field takes when it is on and off.
(define-record-type <scanning-setting>
  (make-scanning-setting key endpoint field on off)
  scanning-setting?
  (key setting-key)
  (endpoint setting-endpoint)
  (field setting-field)
  (on setting-on)
  (off setting-off))

;; Every analysis switch this program manages, in the order a plan lists them.
(define scanning-settings
  (list (make-scanning-setting 'codeql?
                               'codeql "state" "configured" "not-configured")
        (make-scanning-setting 'ai-scan?
                               'ai-scan "pr_scan" "enabled" "disabled")
        (make-scanning-setting 'ai-repository-scan?
                               'ai-scan "repository_scan" "enabled" "disabled")))

;;; ERRORS

(define (fail template . arguments)
  "Raise an error naming this program, TEMPLATE formatted with ARGUMENTS."
  (error (apply format #f
                (string-append "gh-styr: " template) arguments)))

;;; LOOKING A SWITCH UP

(define (setting-for key)
  "Return the descriptor of KEY, or #f when no analysis answers to it."
  (find (lambda (setting)
          (eq? (setting-key setting) key)) scanning-settings))

(define (scanning-key? key)
  "Return #t when KEY is an analysis switch this program manages."
  (and (setting-for key) #t))

(define (check-scanning key value)
  "Return VALUE when KEY takes it, else raise naming KEY."
  (unless (setting-for key)
    (fail "~s is not an analysis switch this program manages" key))
  (unless (boolean? value)
    (fail "~s takes #t or #f, got ~s" key value)) value)

;;; THE TWO DIRECTIONS A SWITCH TRAVELS

(define (scanning-endpoint key)
  "Return the endpoint the switch KEY lives on, as a word."
  (let ((setting (setting-for key)))
    (unless setting
      (fail "~s is not an analysis switch this program manages" key))
    (setting-endpoint setting)))

(define (answer-for setting codeql-answer ai-answer)
  "Return the answer the endpoint SETTING lives on gave."
  (if (eq? (setting-endpoint setting)
           'codeql) codeql-answer ai-answer))

(define (scanning-answer key codeql-answer ai-answer)
  "Return #t when the forge says the switch KEY is on.

CODEQL-ANSWER is the code scanning default setup answer and AI-ANSWER the
AI Scan answer: each switch reads the one its endpoint gave, and a field the
answer does not carry is a switch that is off."
  (let ((setting (setting-for key)))
    (unless setting
      (fail "~s is not an analysis switch this program manages" key))
    (let ((answer (answer-for setting codeql-answer ai-answer)))
      (and (pair? answer)
           (equal? (assoc-ref answer
                              (setting-field setting))
                   (setting-on setting)) #t))))

(define (scanning-write key value)
  "Return `(FIELD . WORD)' -- what the request for the switch KEY carries."
  (let ((setting (setting-for key)))
    (unless setting
      (fail "~s is not an analysis switch this program manages" key))
    (check-scanning key value)
    (cons (setting-field setting)
          (if value
              (setting-on setting)
              (setting-off setting)))))
