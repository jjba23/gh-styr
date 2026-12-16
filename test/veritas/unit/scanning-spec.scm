;; gh-styr --- test: veritas/unit/scanning-spec
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (veritas unit scanning-spec)
  #:use-module (gh-styr scanning)
  #:use-module (veritas all))

;;; CONSTANTS

;; What `GET /repos/OWNER/NAME/code-scanning/default-setup' answers for a
;; repository whose CodeQL default setup is on.
(define CODEQL-ON
  '(("state" . "configured") ("query_suite" . "default")
    ("threat_model" . "remote")))

;; ... and for one where it is not.
(define CODEQL-OFF
  '(("state" . "not-configured") ("languages" . #("actions"))))

;; What `GET /repos/OWNER/NAME/code-scanning/ai-scan' answers.
(define AI-ON
  '(("pr_scan" . "enabled") ("repository_scan" . "disabled")))

(define AI-OFF
  '(("pr_scan" . "disabled") ("repository_scan" . "disabled")))

;;; HELPERS

(define (raises? thunk)
  "Return #t when calling THUNK raises."
  (catch #t
         (lambda ()
           (thunk) #f)
         (lambda arguments
           #t)))

;;; SUITES

(define keys-suite
  (suite "The scanning a file may declare"
         (test "the three switches are managed keys"
               (begin
                 (assert-true (scanning-key? 'codeql?))
                 (assert-true (scanning-key? 'ai-scan?))
                 (assert-true (scanning-key? 'ai-repository-scan?))))
         (test "a repository setting is not a scanning key"
               (assert-false (scanning-key? 'has-wiki?)))
         (test "a scanning key takes a boolean, and nothing else"
               (begin
                 (assert-eq #:expect #t
                            #:got (check-scanning 'codeql? #t))
                 (assert-true (raises? (lambda ()
                                         (check-scanning 'codeql? "yes"))))
                 (assert-true (raises? (lambda ()
                                         (check-scanning 'nope #t))))))))

(define answer-suite
  (suite "What the forge says the scanning is"
         (test "codeql is on when the default setup is configured"
               (begin
                 (assert-eq #:expect #t
                            #:got (scanning-answer 'codeql? CODEQL-ON AI-OFF))
                 (assert-eq #:expect #f
                            #:got (scanning-answer 'codeql? CODEQL-OFF AI-OFF))))
         (test "each AI Scan switch reads its own field"
               (begin
                 (assert-eq #:expect #t
                            #:got (scanning-answer 'ai-scan? CODEQL-OFF AI-ON))
                 (assert-eq #:expect #f
                            #:got (scanning-answer 'ai-repository-scan?
                                                   CODEQL-OFF AI-ON))))
         (test "a repository without CodeQL anywhere reads as off"
               (assert-eq #:expect #f
                          #:got (scanning-answer 'codeql?
                                                 '() AI-OFF)))))

(define write-suite
  (suite "The request a scanning switch becomes"
         (test "codeql is a state of the default setup"
               (assert-equal #:expect '("state" . "configured")
                             #:got (scanning-write 'codeql? #t))
               (assert-equal #:expect '("state" . "not-configured")
                             #:got (scanning-write 'codeql? #f)))
         (test "AI Scan switches are a field of the ai-scan endpoint"
               (assert-equal #:expect '("pr_scan" . "enabled")
                             #:got (scanning-write 'ai-scan? #t))
               (assert-equal #:expect '("repository_scan" . "disabled")
                             #:got (scanning-write 'ai-repository-scan? #f)))
         (test "the endpoint is the one the key lives on"
               (assert-eq #:expect 'codeql
                          #:got (scanning-endpoint 'codeql?))
               (assert-eq #:expect 'ai-scan
                          #:got (scanning-endpoint 'ai-scan?))
               (assert-eq #:expect 'ai-scan
                          #:got (scanning-endpoint 'ai-repository-scan?)))))

(define (spec)
  (veritas-run keys-suite answer-suite write-suite))
