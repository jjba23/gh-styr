;; gh-styr --- test: veritas/unit/commands-spec
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (veritas unit commands-spec)
  #:use-module (gh-styr branches)
  #:use-module (srfi srfi-1)
  #:use-module (gh-styr commands)
  #:use-module (gh-styr config)
  #:use-module (gh-styr github)
  #:use-module (gh-styr plan)
  #:use-module (gh-styr rulesets)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (veritas all))

;;; CONSTANTS

;; A scratch directory of this run's own, so two runs never read each other's
;; requests, and nothing is written into the tree.
(define SCRATCH
  (format #f "/tmp/gh-styr-commands-~a-~a"
          (getpid)
          (cdr (gettimeofday))))

(define FAKE-GH
  "test/fixtures/fake-gh/gh")

;;; HELPERS

(define (scratch-file name)
  "Return the path of NAME in this run's scratch directory."
  (format #f "~a/~a" SCRATCH name))

(define (recorded name)
  "Return the text of what the fake `gh' recorded in NAME, or \"\"."
  (let ((path (scratch-file name)))
    (if (file-exists? path)
        (call-with-input-file path
          get-string-all) "")))

(define (read-file path)
  "Return the whole of PATH."
  (call-with-input-file path
    get-string-all))

(define (declared options)
  "Return the one repository OPTIONS declares."
  (car (apply repos! (list (apply repository "jjba23/gh-styr" options)))))

;;; SUITES

(define plan-suite
  (suite "The plan of one repository, as data"
         (test "a declaration the forge already matches has no changes"
               (let ((changes (repository-plan
                               (declared (list #:has-wiki? #f
                                               #:topics '("scheme" "guile"))))))
                 (assert-equal #:expect '()
                               #:got changes)))
         (test "a declaration that differs reports each difference"
               (let ((changes (repository-plan
                               (declared (list #:has-wiki? #t
                                               #:topics '("guile"))))))
                 (assert-equal #:expect 2
                               #:got (length changes))
                 (assert-eq #:expect 'has-wiki?
                            #:got (change-key (car changes)))
                 (assert-eq #:expect 'topics
                            #:got (change-key (cadr changes)))))))

(define apply-suite
  (suite "Applying the changes of one repository"
         (test "nothing to apply sends nothing and answers #f"
               (assert-eq #:expect #f
                          #:got (apply-changes! "jjba23/gh-styr" '())))
         (test "the patch and the topics travel as their own requests"
               (let* ((changes (repository-plan
                                (declared (list #:has-wiki? #t
                                                #:topics '("guile"))))))
                 (assert-eq #:expect #t
                            #:got (apply-changes! "jjba23/gh-styr" changes))
                 (assert-contains #:expect (recorded "calls")
                  #:got "--method PATCH /repos/jjba23/gh-styr --input")
                 (assert-contains #:expect (recorded "calls")
                  #:got "--method PUT /repos/jjba23/gh-styr/topics")))))

(define snapshot-suite
  (suite "Writing the snapshot"
         (test "the account is written and the count comes back"
               (let ((out (scratch-file "written.scm")))
                 (assert-equal #:expect 1
                               #:got (write-snapshot out #f))
                 (assert-contains #:expect (read-file out)
                  #:got "(repository \"jjba23/gh-styr\"")))
         (test "an existing file is left alone unless told otherwise"
               (let ((out (scratch-file "kept.scm")))
                 (call-with-output-file out
                   (lambda (port)
                     (display ";; mine\n" port)))
                 (assert-error (lambda ()
                                 (write-snapshot out #f)))
                 (assert-equal #:expect ";; mine\n"
                               #:got (read-file out))))))

(define (recorded-bodies)
  "Return the bodies the fake `gh' was handed."
  (let ((path (scratch-file "bodies")))
    (if (file-exists? path)
        (read-file path)
        "")))

;;; SUITES

(define (trunk-declaration)
  "Return the fixture repository with trunk protected, enforce-admins off.

The live fixture has the check, one review and linear history on, so that one
switch is the only difference."
  (car (repos! (repository "jjba23/gh-styr"
                           #:branches
                           (list (branch "trunk"
                                         #:required-checks '("ci/test")
                                         #:strict-checks? #t
                                         #:required-reviews 1
                                         #:dismiss-stale-reviews? #t
                                         #:enforce-admins? #f
                                         #:required-linear-history? #t))))))

(define branches-suite
  (suite "Branch protection in a run"
         (test "a branch protection that differs is one named change"
               (let ((changes (repository-plan (trunk-declaration))))
                 (assert-equal #:expect 1
                               #:got (length changes))
                 (assert-equal #:expect (string->symbol
                                        "branch trunk: enforce-admins?")
                               #:got (change-key (car changes)))))
         (test "applying a drifted branch sends one PUT of its protection"
               (let* ((repository (trunk-declaration))
                      (changes (repository-plan repository)))
                 (assert-eq #:expect #t
                            #:got (apply-repository! repository changes))
                 (assert-contains #:expect (recorded "calls")
                  #:got
                  "--method PUT /repos/jjba23/gh-styr/branches/trunk/protection --input")
                 (assert-contains #:expect (recorded-bodies)
                                  #:got "\"enforce_admins\":false")
                 (assert-contains #:expect (recorded-bodies)
                                  #:got "\"contexts\":[\"ci/test\"]")))))

(define filter-suite
  (suite "The repositories a run selects"
         (let ((repos (repos! (defaults #:owner "jjba23")
                              (repository "first")
                              (repository "second"))))
           (test "an empty pattern selects every declared repository"
                 (assert-equal #:expect 2
                               #:got (length (select-repositories repos ""))))
           (test "a pattern selects what matches, by name"
                 (let ((selected (select-repositories repos "first")))
                   (assert-equal #:expect 1
                                 #:got (length selected))
                   (assert-equal #:expect "jjba23/first"
                                 #:got (repository-name (car selected)))))
           (test "a pattern that matches nothing names itself in the error"
                 (assert-error (lambda ()
                                 (select-repositories repos "nope")))))))

(define (analysis-declaration)
  "Return the fixture repository asking for the analysis and a new ruleset.

The ruleset is named `release-rules', which the fixture does not hold, so the
plan asks for it and the apply creates it."
  (car (repos! (repository "jjba23/gh-styr"
                           #:codeql? #t
                           #:ai-scan? #t
                           #:ai-repository-scan? #t
                           #:rulesets (list (ruleset "release-rules"
                                                     #:rules (list (ruleset-rule 'deletion))))))))

(define scanning-suite
  (suite "The analysis and the ruleset in a run"
         (test
          "the plan reports the switches and the ruleset the file asks for"
          (let* ((changes (repository-plan (analysis-declaration)))
                 (keys (map change-key changes)))
            (assert-equal #:expect 4
                          #:got (length changes))
            (assert-true (any (lambda (key)
                                (eq? key
                                     'codeql?)) keys))
            (assert-true (any (lambda (key)
                                (eq? key
                                     'ai-scan?)) keys))
            (assert-true (any (lambda (key)
                                (eq? key
                                     'ai-repository-scan?)) keys))
            (assert-true (any (lambda (key)
                                (equal? key
                                        (string->symbol
                                         "ruleset release-rules: present")))
                              keys))))
         (test "applying sends one request per endpoint, and one per ruleset"
               (let* ((repository (analysis-declaration))
                      (changes (repository-plan repository)))
                 (assert-eq #:expect #t
                            #:got (apply-repository! repository changes))
                 (assert-contains #:expect (recorded "calls")
                  #:got
                  "--method PATCH /repos/jjba23/gh-styr/code-scanning/default-setup --input")
                 (assert-contains #:expect (recorded "calls")
                  #:got
                  "--method PATCH /repos/jjba23/gh-styr/code-scanning/ai-scan --input")
                 (assert-contains #:expect (recorded "calls")
                  #:got "--method POST /repos/jjba23/gh-styr/rulesets --input")
                 (assert-contains #:expect (recorded-bodies)
                                  #:got "\"state\":\"configured\"")
                 (assert-contains #:expect (recorded-bodies)
                                  #:got "\"pr_scan\":\"enabled\"")
                 (assert-contains #:expect (recorded-bodies)
                                  #:got "\"repository_scan\":\"enabled\"")
                 (assert-contains #:expect (recorded-bodies)
                                  #:got "\"name\":\"release-rules\"")))
         (test "a ruleset the forge already holds is replaced by its id"
               (let* ((repository (car (repos! (repository "jjba23/gh-styr"
                                                           #:rulesets (list (ruleset
                                                                             "branch-ruleset"
                                                                             #:enforcement 'disabled))))))
                      (changes (repository-plan repository)))
                 (apply-repository! repository changes)
                 (assert-contains #:expect (recorded "calls")
                  #:got
                  "--method PUT /repos/jjba23/gh-styr/rulesets/26277229 --input")))))

(define (spec)
  (unless (file-exists? SCRATCH)
    (mkdir SCRATCH))
  (setenv "FAKE_GH_DIR" SCRATCH)
  (gh-program FAKE-GH)
  (veritas-run plan-suite
               apply-suite
               snapshot-suite
               filter-suite
               branches-suite
               scanning-suite))
