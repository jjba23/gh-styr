;; gh-styr --- test: veritas/unit/rulesets-spec
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (veritas unit rulesets-spec)
  #:use-module (gh-styr rulesets)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (json)
  #:use-module (srfi srfi-1)
  #:use-module (veritas all))

;;; CONSTANTS

;; The answer `GET /repos/OWNER/NAME/rulesets/26277229' gives for the branch
;; ruleset this account uses: the fixture is that answer, read the way the
;; transport reads it.
(define LIVE
  (call-with-input-file "test/fixtures/fake-gh/ruleset.json"
    (lambda (port)
      (json-string->scm (get-string-all port)))))

;;; HELPERS

(define (parameter rule key)
  "Return the value KEY has in RULE's parameters."
  (assoc-ref (ruleset-rule-parameters rule) key))

(define (raises? thunk)
  "Return #t when calling THUNK raises."
  (catch #t
         (lambda ()
           (thunk) #f)
         (lambda arguments
           #t)))

(define (rule-of ruleset type)
  "Return the rule of TYPE in RULESET, or #f."
  (find (lambda (rule)
          (eq? (ruleset-rule-type rule) type))
        (ruleset-rules ruleset)))

;;; SUITES

(define defaults-suite
  (suite "A ruleset form and the defaults it starts from"
         (test "a ruleset with nothing stated protects the default branch"
               (let ((set (ruleset "branch-ruleset")))
                 (assert-equal #:expect "branch-ruleset"
                               #:got (ruleset-name set))
                 (assert-eq #:expect 'active
                            #:got (ruleset-enforcement set))
                 (assert-eq #:expect 'branch
                            #:got (ruleset-target set))
                 (assert-equal #:expect '("~DEFAULT_BRANCH")
                               #:got (ruleset-include set))
                 (assert-equal #:expect '()
                               #:got (ruleset-exclude set))
                 (assert-equal #:expect '()
                               #:got (ruleset-rules set))
                 (assert-equal #:expect '()
                               #:got (ruleset-bypass-actors set))))
         (test "a stated key overrides its default"
               (let ((set (ruleset "release-branches"
                                   #:enforcement 'evaluate
                                   #:target 'tag
                                   #:include '("refs/heads/release/*")
                                   #:exclude '("release/old"))))
                 (assert-eq #:expect 'evaluate
                            #:got (ruleset-enforcement set))
                 (assert-eq #:expect 'tag
                            #:got (ruleset-target set))
                 (assert-equal #:expect '("refs/heads/release/*")
                               #:got (ruleset-include set))
                 (assert-equal #:expect '("release/old")
                               #:got (ruleset-exclude set))))

         (test "a rule with no parameters is just its type"
               (let ((rule (ruleset-rule 'deletion)))
                 (assert-eq #:expect 'deletion
                            #:got (ruleset-rule-type rule))
                 (assert-equal #:expect '()
                               #:got (ruleset-rule-parameters rule))))
         (test "a rule that takes parameters starts from their defaults"
               (let ((rule (ruleset-rule 'pull-request)))
                 (assert-eq #:expect 0
                            #:got (parameter rule
                                             'required-approving-review-count))
                 (assert-eq #:expect #f
                            #:got (parameter rule
                                             'dismiss-stale-reviews-on-push?))
                 (assert-equal #:expect '(merge squash rebase)
                               #:got (parameter rule
                                                'allowed-merge-methods))))
         (test "a code scanning tool defaults to blocking on high alerts"
               (let ((tool (code-scanning-tool "CodeQL")))
                 (assert-equal #:expect "CodeQL"
                               #:got (code-scanning-tool-name tool))
                 (assert-eq #:expect 'high-or-higher
                            #:got (code-scanning-tool-security-alerts-threshold
                                   tool))
                 (assert-eq #:expect 'errors
                            #:got (code-scanning-tool-alerts-threshold tool))))
         (test "a bypass actor defaults to always"
               (let ((actor (bypass-actor 'repository-role 5)))
                 (assert-eq #:expect 'repository-role
                            #:got (bypass-actor-type actor))
                 (assert-equal #:expect 5
                               #:got (bypass-actor-id actor))
                 (assert-eq #:expect 'always
                            #:got (bypass-actor-mode actor))))))

(define validation-suite
  (suite "A ruleset that says something it cannot mean"
         (test "an unknown key is refused"
               (assert-true (raises? (lambda ()
                                       (ruleset "x"
                                                #:enforced #t)))))
         (test "enforcement is one of the three GitHub takes"
               (begin
                 (assert-true (raises? (lambda ()
                                         (ruleset "x"
                                                  #:enforcement 'on))))
                 (assert-eq #:expect 'disabled
                            #:got (ruleset-enforcement (ruleset "x"
                                                                #:enforcement 'disabled)))))
         (test "target is branch, tag or push"
               (assert-true (raises? (lambda ()
                                       (ruleset "x"
                                                #:target 'release)))))
         (test "include and exclude are lists of ref patterns"
               (begin
                 (assert-true (raises? (lambda ()
                                         (ruleset "x"
                                                  #:include "main"))))
                 (assert-true (raises? (lambda ()
                                         (ruleset "x"
                                                  #:include '("")))))))
         (test "rules must be rule forms"
               (assert-true (raises? (lambda ()
                                       (ruleset "x"
                                                #:rules '("deletion"))))))
         (test "one rule type appears once in a ruleset"
               (assert-true (raises? (lambda ()
                                       (ruleset "x"
                                                #:rules (list (ruleset-rule 'deletion)
                                                              (ruleset-rule 'deletion)))))))
         (test "an unknown rule type is refused"
               (assert-true (raises? (lambda ()
                                       (ruleset-rule 'no-such-rule)))))
         (test "a rule key takes what its type says"
               (begin
                 (assert-true (raises? (lambda ()
                                         (ruleset-rule 'deletion
                                                       #:enforce #t))))
                 (assert-true (raises? (lambda ()
                                         (ruleset-rule 'pull-request
                                                       #:required-approving-review-count
                                                       11))))
                 (assert-true (raises? (lambda ()
                                         (ruleset-rule 'pull-request
                                                       #:allowed-merge-methods '
                                                       ("cherry-pick")))))))
         (test "a bypass actor says who, and how they bypass"
               (begin
                 (assert-true (raises? (lambda ()
                                         (bypass-actor 'wizard 5))))
                 (assert-true (raises? (lambda ()
                                         (bypass-actor 'repository-role 5
                                                       #:mode 'sometimes))))
                 (assert-eq #:expect 'organization-admin
                            #:got (bypass-actor-type (bypass-actor 'organization-admin)))))
         (test "a code scanning tool takes the thresholds GitHub takes"
               (begin
                 (assert-true (raises? (lambda ()
                                         (code-scanning-tool "CodeQL"
                                                             #:alerts-threshold 'loud))))
                 (assert-true (raises? (lambda ()
                                         (code-scanning-tool ""))))))
         (test "two rulesets with one name are refused"
               (assert-true (raises? (lambda ()
                                       (check-rulesets (list (ruleset
                                                              "branch-ruleset")
                                                             (ruleset
                                                              "branch-ruleset")))))))
         (test "a list of distinct valid rulesets is accepted"
               (assert-equal #:expect 2
                             #:got (length (check-rulesets (list (ruleset
                                                                  "one")
                                                                 (ruleset
                                                                  "two"))))))))

(define body-suite
  (suite "The request a ruleset becomes"
         (test "the ruleset is one object with its conditions and rules"
               (let* ((set (ruleset "branch-ruleset"
                                    #:rules (list (ruleset-rule 'deletion)
                                                  (ruleset-rule 'required-signatures))
                                    #:bypass-actors (list (bypass-actor 'repository-role
                                                                        5))))
                      (body (ruleset-body set)))
                 (assert-equal #:expect "branch-ruleset"
                               #:got (assoc-ref body "name"))
                 (assert-equal #:expect "branch"
                               #:got (assoc-ref body "target"))
                 (assert-equal #:expect "active"
                               #:got (assoc-ref body "enforcement"))
                 (assert-equal #:expect '(("ref_name"
                                           ("include" . #("~DEFAULT_BRANCH"))
                                           ("exclude" . #())))
                               #:got (assoc-ref body "conditions"))
                 (let ((rules (assoc-ref body "rules")))
                   (assert-true (vector? rules)
                                #:name "rules is a JSON array")
                   (assert-equal #:expect '((("type" . "deletion"))
                                            (("type" . "required_signatures")))
                                 #:got (vector->list rules)))
                 (let ((actors (assoc-ref body "bypass_actors")))
                   (assert-equal #:expect '(("actor_id" . 5)
                                            ("actor_type" . "RepositoryRole")
                                            ("bypass_mode" . "always"))
                                 #:got (vector-ref actors 0)))))
         (test "a pull request rule states every parameter GitHub reports"
               (let* ((set (ruleset "x"
                                    #:rules (list (ruleset-rule 'pull-request
                                                                #:required-approving-review-count
                                                                1
                                                                #:require-code-owner-review?
                                                                #t
                                                                #:allowed-merge-methods '
                                                                (squash rebase)))))
                      (parameters (assoc-ref (vector-ref (assoc-ref (ruleset-body
                                                                     set)
                                                                    "rules") 0)
                                             "parameters")))
                 (assert-equal #:expect 1
                               #:got (assoc-ref parameters
                                      "required_approving_review_count"))
                 (assert-eq #:expect #t
                            #:got (assoc-ref parameters
                                             "require_code_owner_review"))
                 (assert-eq #:expect #f
                            #:got (assoc-ref parameters
                                             "dismiss_stale_reviews_on_push"))
                 (assert-equal #:expect #("squash" "rebase")
                               #:got (assoc-ref parameters
                                                "allowed_merge_methods"))
                 (assert-equal #:expect #()
                               #:got (assoc-ref parameters
                                                "required_reviewers"))))
         (test "a code scanning rule names the tools that must report"
               (let* ((set (ruleset "x"
                                    #:rules (list (ruleset-rule 'code-scanning
                                                                #:tools (list (code-scanning-tool
                                                                               "CodeQL"))))))
                      (tools (assoc-ref (assoc-ref (vector-ref (assoc-ref (ruleset-body
                                                                           set)
                                                                "rules") 0)
                                                   "parameters")
                                        "code_scanning_tools")))
                 (assert-equal #:expect '(("tool" . "CodeQL")
                                          ("security_alerts_threshold" . "high_or_higher")
                                          ("alerts_threshold" . "errors"))
                               #:got (vector-ref tools 0))))
         (test "a code quality rule names the severity it blocks on"
               (let* ((set (ruleset "x"
                                    #:rules (list (ruleset-rule 'code-quality
                                                                #:severity 'warnings)))))
                 (assert-equal #:expect "warnings"
                               #:got (assoc-ref (assoc-ref (vector-ref (assoc-ref
                                                                        (ruleset-body
                                                                         set)
                                                                        "rules")
                                                                       0)
                                                           "parameters")
                                                "severity"))))))

(define live-suite
  (suite "What the forge says a ruleset is"
         (test "the live ruleset decodes to the declaration that asks for it"
               (let ((set (capture-ruleset LIVE)))
                 (assert-equal #:expect "branch-ruleset"
                               #:got (ruleset-name set))
                 (assert-eq #:expect 'active
                            #:got (ruleset-enforcement set))
                 (assert-equal #:expect '("~DEFAULT_BRANCH")
                               #:got (ruleset-include set))
                 (assert-equal #:expect '()
                               #:got (ruleset-exclude set))
                 (assert-equal #:expect 8
                               #:got (length (ruleset-rules set)))
                 (let ((pull (rule-of set
                                      'pull-request)))
                   (assert-eq #:expect 1
                              #:got (parameter pull
                                               'required-approving-review-count))
                   (assert-eq #:expect #t
                              #:got (parameter pull
                                               'require-code-owner-review?))
                   (assert-equal #:expect '(squash rebase)
                                 #:got (parameter pull
                                                  'allowed-merge-methods)))
                 (let ((actors (ruleset-bypass-actors set)))
                   (assert-equal #:expect 1
                                 #:got (length actors))
                   (assert-eq #:expect 'repository-role
                              #:got (bypass-actor-type (car actors)))
                   (assert-equal #:expect 5
                                 #:got (bypass-actor-id (car actors))))))
         (test
          "a live ruleset with a rule this version cannot state is not captured"
          ;; The rule `commit_message_pattern' is not in the table, so a
          ;; snapshot that wrote this ruleset would silently drop it.
          (let ((live (cons (cons "rules"
                                  (vector (list (cons "type"
                                                 "commit_message_pattern"))))
                            (filter (lambda (pair)
                                      (not (equal? (car pair) "rules"))) LIVE))))
            (assert-false (capture-ruleset live))))
         (test
          "a captured ruleset encoded again asks for what the forge holds"
          (let* ((set (capture-ruleset LIVE))
                 (body (ruleset-body set)))
            (assert-equal #:expect "branch-ruleset"
                          #:got (assoc-ref body "name"))
            (assert-equal #:expect 8
                          #:got (vector-length (assoc-ref body "rules")))
            (assert-equal #:expect "active"
                          #:got (assoc-ref body "enforcement"))))))

(define more-rules-suite
  (suite "The rules a ruleset carries besides the ones a branch protection has"
         (test "creation and update are rules of their own"
               (let ((set (ruleset "x"
                                   #:rules (list (ruleset-rule 'creation)
                                                 (ruleset-rule 'update)))))
                 (assert-equal #:expect 2
                               #:got (length (ruleset-rules set)))
                 (assert-eq #:expect #f
                            #:got (parameter (rule-of set 'update)
                                             'update-allows-fetch-and-merge))
                 (assert-eq #:expect #t
                            #:got (parameter (rule-of
                                              (ruleset "x"
                                                       #:rules
                                                       (list (ruleset-rule
                                                              'update
                                                              #:update-allows-fetch-and-merge?
                                                              #t)))
                                             'update)
                                             'update-allows-fetch-and-merge?))))
         (test "required status checks name the checks and whether they are strict"
               (let* ((set (ruleset "x"
                                    #:rules
                                    (list (ruleset-rule
                                           'required-status-checks
                                           #:checks
                                           '((("context" . "ci/test")))
                                           #:strict-required-status-checks-policy?
                                           #t))))
                      (parameters (assoc-ref
                                   (vector-ref (assoc-ref (ruleset-body set)
                                                          "rules")
                                               0)
                                   "parameters")))
                 (assert-eq #:expect #t
                            #:got (assoc-ref
                                   parameters
                                   "strict_required_status_checks_policy"))
                 (assert-equal #:expect #((("context" . "ci/test")))
                               #:got (assoc-ref parameters
                                                "required_status_checks"))))
         (test "an empty list and an empty array are one answer"
               ;; A file writes `'()' where GitHub reports `[]'; a ruleset that
               ;; named one and read the other would drift forever.
               (let* ((set (capture-ruleset LIVE))
                      (pull (rule-of set 'pull-request)))
                 (assert-true (rule-parameter-equal?
                               'pull-request 'required-reviewers
                               (parameter pull 'required-reviewers)
                               '()))
                 (assert-equal #:expect #()
                               #:got (assoc-ref
                                      (assoc-ref
                                       (vector-ref
                                        (assoc-ref
                                         (ruleset-body
                                          (ruleset "x"
                                                   #:rules
                                                   (list (ruleset-rule
                                                          'pull-request
                                                          #:required-reviewers
                                                          '()))))
                                         "rules")
                                        0)
                                       "parameters")
                                      "required_reviewers"))))))

(define live-checks
  '(("name" . "checks")
    ("target" . "branch")
    ("enforcement" . "active")
    ("conditions" . (("ref_name" . (("include" . #("~DEFAULT_BRANCH"))
                                    ("exclude" . #())))))
    ("rules" . #((("type" . "required_status_checks")
                  ("parameters" . (("do_not_enforce_on_create" . #f)
                                   ("required_status_checks" . #((("context" . "ci/test")
                                                                 ("integration_id" . 15368))))
                                   ("strict_required_status_checks_policy" . #t))))))
    ("bypass_actors" . #())))

(define captured-rules-suite
  (suite "A live ruleset of a rule type this version states"
         (test "the required status checks come back as the declaration"
               (let* ((set (capture-ruleset live-checks))
                      (rule (rule-of set 'required-status-checks)))
                 (assert-true (ruleset? set))
                 (assert-eq #:expect #t
                            #:got (parameter
                                   rule 'strict-required-status-checks-policy?))
                 (assert-equal #:expect #((("context" . "ci/test")
                                           ("integration_id" . 15368)))
                               #:got (parameter rule 'checks))))
         (test "a captured ruleset is encoded as the body the forge reported"
               (let ((body (ruleset-body (capture-ruleset live-checks))))
                 (assert-equal #:expect 1
                               #:got (vector-length (assoc-ref body "rules")))))))

(define (spec)
  (veritas-run defaults-suite validation-suite body-suite live-suite
               more-rules-suite captured-rules-suite))
