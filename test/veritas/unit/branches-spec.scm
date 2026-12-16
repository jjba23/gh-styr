;; gh-styr --- test: veritas/unit/branches-spec
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (veritas unit branches-spec)
  #:use-module (gh-styr branches)
  #:use-module (ice-9 format)
  #:use-module (veritas all))

;;; CONSTANTS

;; The answer `GET /repos/OWNER/NAME/branches/BRANCH/protection' gives for a
;; trunk protected with one status check, one review and linear history.
(define LIVE
  '(("required_status_checks"
     ("strict" . #t)
     ("contexts" . #("ci/test")))
    ("enforce_admins"
     ("enabled" . #t))
    ("required_pull_request_reviews"
     ("dismiss_stale_reviews" . #t)
     ("require_code_owner_reviews" . #f)
     ("required_approving_review_count" . 1)
     ("require_last_push_approval" . #f))
    ("required_linear_history"
     ("enabled" . #t))
    ("allow_force_pushes"
     ("enabled" . #f))
    ("allow_deletions"
     ("enabled" . #f))
    ("block_creations"
     ("enabled" . #f))
    ("required_conversation_resolution"
     ("enabled" . #f))
    ("lock_branch"
     ("enabled" . #f))
    ("allow_fork_syncing"
     ("enabled" . #f))))

;;; HELPERS

(define (option branch key)
  "Return the value KEY has in BRANCH's expanded options."
  (assoc-ref (branch-options branch) key))

(define (raises? thunk)
  "Return #t when calling THUNK raises."
  (catch #t
    (lambda ()
      (thunk) #f)
    (lambda arguments #t)))

;;; SUITES

(define defaults-suite
  (suite "A branch form and the defaults it starts from"
         (test "a branch with nothing stated carries every default"
               (let ((trunk (branch "trunk")))
                 (assert-equal #:expect "trunk"
                               #:got (branch-name trunk))
                 (assert-equal #:expect '()
                               #:got (option trunk 'required-checks))
                 (assert-equal #:expect #f
                               #:got (option trunk 'strict-checks?))
                 (assert-equal #:expect 0
                               #:got (option trunk 'required-reviews))
                 (assert-eq #:expect #f
                            #:got (option trunk 'enforce-admins?))
                 (assert-eq #:expect #f
                            #:got (option trunk 'required-linear-history?))
                 (assert-eq #:expect #f
                            #:got (option trunk 'allow-force-pushes?))))
         (test "a stated key overrides its default"
               (let ((trunk (branch "trunk"
                                    #:required-checks '("ci/test")
                                    #:strict-checks? #t
                                    #:enforce-admins? #t
                                    #:required-reviews 2)))
                 (assert-equal #:expect '("ci/test")
                               #:got (option trunk 'required-checks))
                 (assert-eq #:expect #t
                            #:got (option trunk 'strict-checks?))
                 (assert-eq #:expect #t
                            #:got (option trunk 'enforce-admins?))
                 (assert-equal #:expect 2
                               #:got (option trunk 'required-reviews))))))

(define validation-suite
  (suite "A branch that says something it cannot mean"
         (test "an unknown key is refused"
               (assert-true (raises? (lambda ()
                                       (branch "trunk" #:enforce #t)))))
         (test "a boolean key takes a boolean"
               (assert-true (raises? (lambda ()
                                       (branch "trunk"
                                               #:enforce-admins? "yes")))))
         (test "required-reviews is a count from zero to six"
               (begin
                 (assert-true (raises? (lambda ()
                                         (branch "trunk"
                                                 #:required-reviews -1))))
                 (assert-true (raises? (lambda ()
                                         (branch "trunk"
                                                 #:required-reviews 7))))
                 (assert-true (raises? (lambda ()
                                         (branch "trunk"
                                                 #:required-reviews "1"))))))
         (test "required-checks is a list of non-empty strings"
               (begin
                 (assert-true (raises? (lambda ()
                                         (branch "trunk"
                                                 #:required-checks "ci/test"))))
                 (assert-true (raises? (lambda ()
                                         (branch "trunk"
                                                 #:required-checks '("")))))))
         (test "strict checks need checks to be strict about"
               (assert-true (raises? (lambda ()
                                       (branch "trunk"
                                               #:strict-checks? #t)))))
         (test "a review option needs a positive review count"
               (assert-true (raises? (lambda ()
                                       (branch "trunk"
                                               #:dismiss-stale-reviews? #t)))))
         (test "a branch name must be a name Git accepts"
               (begin
                 (assert-true (raises? (lambda ()
                                         (branch ""))))
                 (assert-true (raises? (lambda ()
                                         (branch "has space"))))
                 (assert-true (raises? (lambda ()
                                         (branch "branch:name"))))
                 (assert-true (raises? (lambda ()
                                         (branch "/leading"))))))
         (test "two branches with one name are refused"
               (assert-true (raises? (lambda ()
                                       (check-branches (list (branch "trunk")
                                                             (branch "trunk")))))))
         (test "a list of distinct valid branches is accepted"
               (assert-equal #:expect 2
                             #:got (length (check-branches
                                            (list (branch "trunk")
                                                  (branch "release/1.0"))))))))

(define body-suite
  (suite "The protection request a branch becomes"
         (test "checks and reviews are objects, booleans are top level"
               (let* ((trunk (branch "trunk"
                                     #:required-checks '("ci/test")
                                     #:strict-checks? #t
                                     #:required-reviews 1
                                     #:dismiss-stale-reviews? #t
                                     #:enforce-admins? #t
                                     #:required-linear-history? #t))
                      (body (branch-protection-body trunk)))
                 (assert-eq #:expect #t
                            #:got (assoc-ref body "enforce_admins"))
                 (assert-eq #:expect #t
                            #:got (assoc-ref body "required_linear_history"))
                 (assert-eq #:expect #f
                            #:got (assoc-ref body "allow_force_pushes"))
                 (let ((checks (assoc-ref body "required_status_checks")))
                   (assert-eq #:expect #t
                              #:got (assoc-ref checks "strict"))
                   (assert-true (vector? (assoc-ref checks "contexts"))
                                #:name "contexts is a JSON array"))
                 (let ((reviews (assoc-ref body
                                           "required_pull_request_reviews")))
                   (assert-equal #:expect 1
                                 #:got (assoc-ref
                                        reviews
                                        "required_approving_review_count"))
                   (assert-eq #:expect #t
                              #:got (assoc-ref reviews
                                               "dismiss_stale_reviews")))))
         (test "an empty checks or reviews object is JSON null"
               (let ((body (branch-protection-body (branch "trunk"))))
                 (assert-eq #:expect 'null
                            #:got (assoc-ref body "required_status_checks"))
                 (assert-eq #:expect 'null
                            #:got (assoc-ref body
                                             "required_pull_request_reviews"))))))

(define live-suite
  (suite "What the forge says a branch protection is"
         (test "a protected branch decodes to the options a file writes"
               (let ((options (branch-live-options LIVE)))
                 (assert-equal #:expect '("ci/test")
                               #:got (assoc-ref options 'required-checks))
                 (assert-eq #:expect #t
                            #:got (assoc-ref options 'strict-checks?))
                 (assert-equal #:expect 1
                               #:got (assoc-ref options 'required-reviews))
                 (assert-eq #:expect #t
                            #:got (assoc-ref options
                                             'dismiss-stale-reviews?))
                 (assert-eq #:expect #t
                            #:got (assoc-ref options 'enforce-admins?))
                 (assert-eq #:expect #t
                            #:got (assoc-ref options
                                             'required-linear-history?))
                 (assert-eq #:expect #f
                            #:got (assoc-ref options
                                             'required-conversation-resolution?))))
         (test "an unprotected branch is every default"
               (let ((options (branch-live-options #f)))
                 (assert-equal #:expect '()
                               #:got (assoc-ref options 'required-checks))
                 (assert-equal #:expect 0
                               #:got (assoc-ref options 'required-reviews))
                 (assert-eq #:expect #f
                            #:got (assoc-ref options 'enforce-admins?))))
         (test "a captured branch is a declaration a snapshot can write"
               (let ((trunk (capture-branch "trunk" LIVE)))
                 (assert-equal #:expect "trunk"
                               #:got (branch-name trunk))
                 (assert-eq #:expect #t
                            #:got (option trunk 'enforce-admins?))
                 (assert-equal #:expect '("ci/test")
                               #:got (option trunk 'required-checks))))))

(define (spec)
  (veritas-run defaults-suite validation-suite body-suite live-suite))
