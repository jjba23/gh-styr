;; gh-styr --- test: veritas/unit/config-spec
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (veritas unit config-spec)
  #:use-module (gh-styr branches)
  #:use-module (gh-styr config)
  #:use-module (gh-styr rulesets)
  #:use-module (veritas all))

;;; CONSTANTS

;; The suite runs from the project's root -- `maak test' enters the manifest
;; there and passes src/ and test/ on the load path -- so a fixture is named
;; from the root rather than from this file, which a loaded module has no way
;; to name.
(define FIXTURE
  "test/fixtures/repos.scm")

;;; HELPERS

(define (declared settings key)
  "Return the value KEY has in SETTINGS, or `(missing)`."
  (let ((pair (assoc key settings)))
    (if pair
        (cdr pair)
        '(missing))))

;;; SUITES

(define defaults-suite
  (suite "Defaults, and what one repository says itself"
         (test "a default reaches a repository that says nothing"
               (let ((repos (repos! (defaults #:owner "jjba23"
                                              #:has-wiki? #f)
                                    (repository "gh-styr"
                                                #:description "a repository"))))
                 (assert-equal #:expect 1
                               #:got (length repos))
                 (assert-equal #:expect #f
                               #:got (declared (repository-settings (car repos))
                                               'has-wiki?))
                 (assert-equal #:expect "a repository"
                               #:got (declared (repository-settings (car repos))
                                               'description))))
         (test "a repository overrides a default"
               (let ((repos (repos! (defaults #:owner "jjba23"
                                              #:has-wiki? #f)
                                    (repository "one"
                                                #:has-wiki? #t))))
                 (assert-equal #:expect #t
                               #:got (declared (repository-settings (car repos))
                                               'has-wiki?))))
         (test "a key nothing declares is not in the settings"
               (let ((repos (repos! (defaults #:owner "jjba23")
                                    (repository "one"
                                                #:description "x"))))
                 (assert-equal #:expect '(missing)
                               #:got (declared (repository-settings (car repos))
                                               'has-wiki?))))))

(define name-suite
  (suite "The name a request is built from"
         (test "a bare name takes the declared owner"
               (let ((repos (repos! (defaults #:owner "jjba23")
                                    (repository "gh-styr"))))
                 (assert-equal #:expect "jjba23/gh-styr"
                               #:got (repository-name (car repos)))))
         (test "a name that already names its owner is left alone"
               (let ((repos (repos! (defaults #:owner "jjba23")
                                    (repository "someone/else"))))
                 (assert-equal #:expect "someone/else"
                               #:got (repository-name (car repos)))))
         (test "a repository may name its own owner"
               (let ((repos (repos! (defaults #:owner "jjba23")
                                    (repository "else"
                                                #:owner "someone"))))
                 (assert-equal #:expect "someone/else"
                               #:got (repository-name (car repos)))))
         (test "the owner is not a setting that is sent"
               (let ((repos (repos! (defaults #:owner "jjba23")
                                    (repository "one"))))
                 (assert-equal #:expect '(missing)
                               #:got (declared (repository-settings (car repos))
                                               'owner))))
         (test "a repository with no owner anywhere is refused"
               (assert-error (lambda ()
                               (repos! (repository "one")))
                             #:name "no owner, no request"))))

(define shape-suite
  (suite "A configuration that says something it cannot mean"
         (test "two defaults forms are refused"
               (assert-error (lambda ()
                               (repos! (defaults #:owner "jjba23")
                                       (defaults #:owner "someone")))
                             #:name "two answers to one question"))
         (test "an unknown key is refused"
               (assert-error (lambda ()
                               (repos! (defaults #:owner "jjba23")
                                       (repository "one"
                                                   #:wikis #t)))
                             #:name "a key no setting answers to"))
         (test "a value with no keyword is refused"
               (assert-error (lambda ()
                               (repos! (defaults #:owner "jjba23")
                                       (repository "one" "description")))
                             #:name "a positional value among the keywords"))))

(define loading-suite
  (suite "A file, read the way a user writes one"
         (test "the fixture declares its repositories, defaults applied"
               (let ((repos (load-config FIXTURE)))
                 (assert-equal #:expect 2
                               #:got (length repos))
                 (assert-equal #:expect "jjba23/first"
                               #:got (repository-name (car repos)))
                 (assert-equal #:expect #f
                               #:got (declared (repository-settings (car repos))
                                               'has-wiki?)
                               #:name "the fixture's default reaches it")
                 (assert-equal #:expect "jjba23/second"
                               #:got (repository-name (cadr repos)))
                 (assert-equal #:expect #t
                               #:got (declared (repository-settings (cadr
                                                                     repos))
                                               'has-wiki?)
                               #:name
                               "a repository in the fixture overrides it")))))

(define filter-suite
  (suite "Choosing the repositories a run selects"
         (test "an empty pattern selects every repository"
               (let ((repos (repos! (defaults #:owner "jjba23")
                                    (repository "gh-styr")
                                    (repository "maak"))))
                 (assert-equal #:expect 2
                               #:got (length (filter-repositories repos "")))
                 (assert-equal #:expect 2
                               #:got (length (filter-repositories repos #f)))))
         (test "a pattern selects the repositories whose name contains it"
               (let* ((repos (repos! (defaults #:owner "jjba23")
                                     (repository "gh-styr")
                                     (repository "maak")
                                     (repository "my-gh-styr-fork")))
                      (selected (filter-repositories repos "gh-styr")))
                 (assert-equal #:expect '("jjba23/gh-styr"
                                          "jjba23/my-gh-styr-fork")
                               #:got (map repository-name selected))))
         (test "the match ignores case"
               (let ((repos (repos! (defaults #:owner "jjba23")
                                    (repository "gh-styr"))))
                 (assert-equal #:expect 1
                               #:got (length (filter-repositories repos "GH-STYR")))))
         (test "a pattern that matches nothing selects nothing"
               (let ((repos (repos! (defaults #:owner "jjba23")
                                    (repository "gh-styr"))))
                 (assert-equal #:expect '()
                               #:got (filter-repositories repos "nope"))))))

(define branches-suite
  (suite "Branch protection in a declaration"
         (test "a repository carries the branches it declares"
               (let* ((repos (repos!
                              (repository "jjba23/one"
                                          #:branches
                                          (list (branch "trunk"
                                                        #:enforce-admins? #t)))))
                      (branches (repository-branches (car repos)))
                      (trunk (car branches)))
                 (assert-equal #:expect 1
                               #:got (length branches))
                 (assert-equal #:expect "trunk"
                               #:got (branch-name trunk))
                 (assert-eq #:expect #t
                            #:got (assoc-ref (branch-options trunk)
                                             'enforce-admins?))))
         (test "defaults may state the branches a repository shares"
               (let* ((repos (repos!
                              (defaults
                               #:owner "jjba23"
                               #:branches
                               (list (branch "trunk" #:enforce-admins? #t)))
                              (repository "one")
                              (repository "two"
                                          #:branches (list (branch "main")))))
                      (one (repository-branches (car repos)))
                      (two (repository-branches (cadr repos))))
                 (assert-equal #:expect "trunk"
                               #:got (branch-name (car one)))
                 (assert-equal #:expect "main"
                               #:got (branch-name (car two)))))
         (test "two branches with one name in one repository are refused"
               (assert-error (lambda ()
                               (repos!
                                (repository "one"
                                            #:branches
                                            (list (branch "trunk")
                                                  (branch "trunk")))))))
         (test "branches must be branch forms"
               (assert-error (lambda ()
                               (repos!
                                (repository "one"
                                            #:branches (list "trunk"))))))
         (test "a branch key is not a repository setting"
               (let* ((repos (repos!
                              (repository "jjba23/one"
                                          #:branches
                                          (list (branch "trunk"
                                                        #:enforce-admins? #t)))))
                      (settings (repository-settings (car repos))))
                 (assert-false (assoc 'branches settings)
                               #:name "the branches live beside the settings")))))

(define rulesets-suite
  (suite "Rulesets in a declaration"
         (test "a repository carries the rulesets it declares"
               (let* ((repos (repos! (repository "jjba23/one"
                                                 #:rulesets (list (ruleset
                                                                   "branch-ruleset"
                                                                   #:rules (list
                                                                            (ruleset-rule 'deletion)))))))
                      (sets (repository-rulesets (car repos))))
                 (assert-equal #:expect 1
                               #:got (length sets))
                 (assert-equal #:expect "branch-ruleset"
                               #:got (ruleset-name (car sets)))))
         (test "defaults may state the rulesets a repository shares"
               (let* ((repos (repos! (defaults #:owner "jjba23"
                                               #:rulesets (list (ruleset
                                                                 "branch-ruleset")))
                                     (repository "one")
                                     (repository "two"
                                                 #:rulesets (list (ruleset
                                                                   "release-branches")))))
                      (one (repository-rulesets (car repos)))
                      (two (repository-rulesets (cadr repos))))
                 (assert-equal #:expect "branch-ruleset"
                               #:got (ruleset-name (car one)))
                 (assert-equal #:expect "release-branches"
                               #:got (ruleset-name (car two)))))
         (test "two rulesets with one name in one repository are refused"
               (assert-error (lambda ()
                               (repos! (repository "one"
                                                   #:rulesets (list (ruleset
                                                                     "branch-ruleset")
                                                                    (ruleset
                                                                     "branch-ruleset")))))))
         (test "rulesets must be ruleset forms"
               (assert-error (lambda ()
                               (repos! (repository "one"
                                                   #:rulesets '("branch-ruleset"))))))
         (test "a ruleset is not a repository setting"
               (let* ((repos (repos! (repository "jjba23/one"
                                                 #:rulesets (list (ruleset
                                                                   "branch-ruleset")))))
                      (settings (repository-settings (car repos))))
                 (assert-false (assoc 'rulesets settings)
                               #:name "the rulesets live beside the settings")))))

(define scanning-suite
  (suite "The analysis a declaration asks for"
         (test "the switches a repository declares are kept"
               (let* ((repos (repos! (repository "jjba23/one"
                                                 #:codeql? #t
                                                 #:ai-scan? #f)))
                      (scanning (repository-scanning (car repos))))
                 (assert-eq #:expect #t
                            #:got (assoc-ref scanning
                                             'codeql?))
                 (assert-eq #:expect #f
                            #:got (assoc-ref scanning
                                             'ai-scan?))
                 (assert-false (assoc 'ai-repository-scan? scanning)
                  #:name "a switch the file does not write is not managed")))
         (test "defaults may state a switch, and a repository override it"
               (let* ((repos (repos! (defaults #:owner "jjba23"
                                               #:codeql? #t)
                                     (repository "one"
                                                 #:codeql? #f)
                                     (repository "two")))
                      (one (repository-scanning (car repos)))
                      (two (repository-scanning (cadr repos))))
                 (assert-eq #:expect #f
                            #:got (assoc-ref one
                                             'codeql?))
                 (assert-eq #:expect #t
                            #:got (assoc-ref two
                                             'codeql?))))
         (test "a switch takes a boolean"
               (assert-error (lambda ()
                               (repos! (repository "jjba23/one"
                                                   #:codeql? "yes")))))
         (test "a switch is not a repository setting"
               (let* ((repos (repos! (repository "jjba23/one"
                                                 #:codeql? #t)))
                      (settings (repository-settings (car repos))))
                 (assert-false (assoc 'codeql? settings)
                               #:name "the analysis lives beside the settings")))))

(define (spec)
  (veritas-run defaults-suite name-suite shape-suite loading-suite
               filter-suite branches-suite rulesets-suite scanning-suite))
