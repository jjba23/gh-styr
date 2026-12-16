;; gh-styr --- test: veritas/unit/plan-spec
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (veritas unit plan-spec)
  #:use-module (gh-styr branches)
  #:use-module (gh-styr plan)
  #:use-module (gh-styr settings)
  #:use-module (srfi srfi-1)
  #:use-module (veritas all))

;; The answer a branch protection read gives for trunk: one strict check and
;; two switches, every other key at its default.
(define BRANCH-LIVE
  '(("required_status_checks"
     ("strict" . #t)
     ("contexts" . #("a" "b")))
    ("enforce_admins"
     ("enabled" . #t))
    ("required_linear_history"
     ("enabled" . #t))))

;;; HELPERS

(define (change-of changes key)
  "Return the change in CHANGES about KEY, or #f."
  (find (lambda (change)
          (eq? (change-key change) key)) changes))

;;; SUITES

(define comparison-suite
  (suite "What counts as a difference"
         (test
          "a repository that already says what the file says has no drift"
          (assert-equal #:expect '()
                        #:got (plan-changes (expand-settings '((has-wiki? . #f)))
                                            '(("has_wiki" . #f))
                                            '())))
         (test
          "a setting that differs is one change, in the direction of the file"
          (let ((changes (plan-changes (expand-settings '((has-wiki? . #f)))
                                       '(("has_wiki" . #t))
                                       '())))
            (assert-equal #:expect 1
                          #:got (length changes))
            (assert-eq #:expect 'has-wiki?
                       #:got (change-key (car changes)))
            (assert-eq #:expect #t
                       #:got (change-from (car changes))
                       #:name "from what the forge holds")
            (assert-eq #:expect #f
                       #:got (change-to (car changes))
                       #:name "to what the file declares")))
         (test "a key the answer omits is a change from the default"
               (let ((changes (plan-changes (expand-settings '((has-discussions? . #t)))
                                            '()
                                            '())))
                 (assert-eq #:expect #f
                            #:got (change-from (car changes))
                            #:name "the forge reports nothing, so it is off")
                 (assert-eq #:expect #t
                            #:got (change-to (car changes)))))
         (test "a key the file does not declare is not compared"
               (let ((changes (plan-changes (expand-settings '())
                                            '(("has_wiki" . #t))
                                            '())))
                 (assert-equal #:expect '()
                  #:got changes
                  #:name "the wiki is on and the file never mentions it")))
         (test "clearing a field converges, however the forge spells it"
               (assert-equal #:expect '()
                             #:got (plan-changes (expand-settings '((description . #f)))
                                                 '(("description" . ""))
                                                 '())
                             #:name
                             "#f against the empty string GitHub reports")
               (assert-equal #:expect '()
                #:got (plan-changes (expand-settings '((description . "")))
                                    '()
                                    '())
                #:name "the empty string against a field that is not there"))
         (test "a nested security switch is compared where it lives"
               (let ((changes (plan-changes (expand-settings '((secret-scanning? . #t)))
                                            '(("security_and_analysis" ("secret_scanning"
                                                                        ("status" . "disabled"))))
                                            '())))
                 (assert-equal #:expect 1
                               #:got (length changes))
                 (assert-eq #:expect 'secret-scanning?
                            #:got (change-key (car changes)))))))

(define topics-suite
  (suite "Topics are a set, not a sequence"
         (test "the same topics in another order are not a change"
               (assert-equal #:expect '()
                             #:got (plan-changes (expand-settings '((topics
                                                                     "guile"
                                                                     "scheme")))
                                                 '()
                                                 '("scheme" "guile"))))
         (test "a missing topic is one change, carrying both lists"
               (let ((changes (plan-changes (expand-settings '((topics "guile"
                                                                "scheme")))
                                            '()
                                            '("guile"))))
                 (assert-equal #:expect 1
                               #:got (length changes))
                 (assert-eq #:expect 'topics
                            #:got (change-key (car changes)))
                 (assert-equal #:expect '("guile")
                               #:got (change-from (car changes)))
                 (assert-equal #:expect '("guile" "scheme")
                               #:got (change-to (car changes)))))))

(define body-suite
  (suite "The request a plan becomes"
         (test "no change, no body"
               (assert-equal #:expect '()
                             #:got (changes->patch-body '()))
               (assert-false (changes->topics '())
                             #:name "and no topics to send"))
         (test "two flat settings are one object"
               (let ((body (changes->patch-body (plan-changes (expand-settings '
                                                               ((has-wiki? . #f)
                                                                (description . "a repository")))
                                                              '(("has_wiki" . #t))
                                                              '()))))
                 (assert-equal #:expect #f
                               #:got (assoc-ref body "has_wiki"))
                 (assert-equal #:expect "a repository"
                               #:got (assoc-ref body "description"))))
         (test "a security switch is nested the way GitHub nests it"
               (let* ((changes (plan-changes (expand-settings '((secret-scanning? . #t)))
                                             '(("security_and_analysis" ("secret_scanning"
                                                                         ("status" . "disabled"))))
                                             '()))
                      (body (changes->patch-body changes))
                      (security (assoc-ref body "security_and_analysis")))
                 (assert-equal #:expect "enabled"
                               #:got (assoc-ref (assoc-ref security
                                                           "secret_scanning")
                                                "status")
                               #:name "the switch is two levels down")))
         (test "topics are the names object, and are not in the patch"
               (let* ((changes (plan-changes (expand-settings '((topics
                                                                 "guile")))
                                             '()
                                             '()))
                      (body (changes->patch-body changes)))
                 (assert-equal #:expect '()
                               #:got body
                               #:name "a PATCH with nothing in it is not sent")
                 (assert-equal #:expect '("guile")
                               #:got (changes->topics changes))))))

(define text-suite
  (suite "What a plan says to a person"
         (test "a change is a line naming the key and both values"
               (let ((text (plan-text "jjba23/gh-styr"
                                      (plan-changes (expand-settings '((has-wiki? . #f)))
                                                    '(("has_wiki" . #t))
                                                    '()))))
                 (assert-contains #:expect text
                                  #:got "jjba23/gh-styr")
                 (assert-contains #:expect text
                                  #:got "has-wiki?")
                 (assert-contains #:expect text
                                  #:got "->")))
         (test "a repository with no change says so rather than nothing"
               (assert-contains #:expect (plan-text "jjba23/gh-styr"
                                                    '())
                                #:got "no drift"))))

(define branch-suite
  (suite "The differences a branch protection declaration needs"
         (test "a declaration matching the live protection has no changes"
               (assert-equal #:expect '()
                             #:got (branch-changes
                                    (branch "trunk"
                                            #:required-checks '("b" "a")
                                            #:strict-checks? #t
                                            #:enforce-admins? #t
                                            #:required-linear-history? #t)
                                    BRANCH-LIVE)))
         (test "a reordered check list is not a change"
               (assert-equal #:expect '()
                             #:got (branch-changes
                                    (branch "trunk"
                                            #:required-checks '("b" "a")
                                            #:strict-checks? #t
                                            #:enforce-admins? #t
                                            #:required-linear-history? #t)
                                    BRANCH-LIVE)))
         (test "a switch that differs is one named change"
               (let ((changes (branch-changes
                               (branch "trunk"
                                       #:required-checks '("a" "b")
                                       #:strict-checks? #t
                                       #:enforce-admins? #f
                                       #:required-linear-history? #t)
                               BRANCH-LIVE)))
                 (assert-equal #:expect 1
                               #:got (length changes))
                 (assert-equal #:expect (string->symbol
                                        "branch trunk: enforce-admins?")
                               #:got (change-key (car changes)))
                 (assert-eq #:expect #t
                            #:got (change-from (car changes)))
                 (assert-eq #:expect #f
                            #:got (change-to (car changes)))))
         (test "an unprotected branch is compared against the defaults"
               (assert-equal #:expect '()
                             #:got (branch-changes (branch "trunk") #f))
               (let ((changes (branch-changes
                               (branch "trunk" #:enforce-admins? #t)
                               #f)))
                 (assert-equal #:expect 1
                               #:got (length changes))
                 (assert-eq #:expect #f
                            #:got (change-from (car changes)))
                 (assert-eq #:expect #t
                            #:got (change-to (car changes)))))
         (test "a change names the branch it belongs to"
               (let ((change (car (branch-changes
                                   (branch "trunk" #:enforce-admins? #t)
                                   #f))))
                 (assert-true (branch-change? (branch "trunk") change))
                 (assert-false (branch-change? (branch "trunk-2") change))))))

(define (spec)
  (veritas-run comparison-suite topics-suite body-suite text-suite
               branch-suite))
