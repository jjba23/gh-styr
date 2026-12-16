;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Repository rulesets: what a `ruleset' form states about one ruleset, and the
;; two directions that statement travels.
;;
;; A ruleset is the newer shape of branch protection: a named object with a
;; target, an enforcement level, the ref names it covers, the set of rules it
;; applies and the actors that may bypass it.  The endpoint replaces the whole
;; object in one request, so a `ruleset' form states the whole ruleset the way
;; a `branch' form states the whole protection of a branch: a key that is not
;; written takes its GitHub default, and `plan' shows turning it off.
;;
;; The rule table is the program's whole idea of a rule: a type, the JSON name
;; GitHub knows it by, and the parameters it takes with the value each one
;; means when it is not written.  The same table encodes the `POST'/'PUT' body
;; and decodes what the forge reports, so a round trip cannot disagree with
;; itself.
;;
;; A rule type this version does not know is not guessed at: `capture-ruleset'
;; answers `#f' rather than write a declaration that would drop it, and
;; `plan' reports it as a rule that `apply' would remove.

;;; Code:

(define-module (gh-styr rulesets)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 optargs)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  #:export (ruleset ruleset?
                    ruleset-name
                    ruleset-target
                    ruleset-enforcement
                    ruleset-include
                    ruleset-exclude
                    ruleset-rules
                    ruleset-bypass-actors
                    ruleset-rule
                    ruleset-rule?
                    ruleset-rule-type
                    ruleset-rule-parameters
                    bypass-actor
                    bypass-actor?
                    bypass-actor-type
                    bypass-actor-id
                    bypass-actor-mode
                    code-scanning-tool
                    code-scanning-tool?
                    code-scanning-tool-name
                    code-scanning-tool-security-alerts-threshold
                    code-scanning-tool-alerts-threshold
                    check-rulesets
                    ruleset-body
                    capture-ruleset
                    rule-type-known?
                    rule-parameter-kind
                    rule-parameter-equal?))

;;; THE WORDS

;; Every word a ruleset, a rule or an actor can say, and how GitHub spells it.
(define enforcements
  '((active . "active") (evaluate . "evaluate")
    (disabled . "disabled")))

(define targets
  '((branch . "branch") (tag . "tag")
    (push . "push")))

(define actor-types
  '((integration . "Integration") (organization-admin . "OrganizationAdmin")
    (repository-role . "RepositoryRole")
    (team . "Team")
    (deploy-key . "DeployKey")
    (user . "User")))

(define bypass-modes
  '((always . "always") (pull-request . "pull_request")
    (exempt . "exempt")))

(define severities
  '((errors . "errors") (warnings . "warnings")
    (notes . "notes")
    (all . "all")))

(define security-alert-thresholds
  '((none . "none") (critical . "critical")
    (high-or-higher . "high_or_higher")
    (medium-or-higher . "medium_or_higher")
    (all . "all")))

(define alert-thresholds
  '((none . "none") (errors . "errors")
    (errors-and-warnings . "errors_and_warnings")
    (all . "all")))

(define merge-methods
  '(merge squash rebase))

;;; THE RECORDS

(define-record-type <ruleset>
  (make-ruleset name
                target
                enforcement
                include
                exclude
                rules
                bypass-actors)
  ruleset?
  (name ruleset-name)
  (target ruleset-target)
  (enforcement ruleset-enforcement)
  (include ruleset-include)
  (exclude ruleset-exclude)
  (rules ruleset-rules)
  (bypass-actors ruleset-bypass-actors))

(define-record-type <ruleset-rule>
  (make-ruleset-rule type parameters) ruleset-rule?
  (type ruleset-rule-type)
  (parameters ruleset-rule-parameters))

(define-record-type <actor>
  (make-actor type id mode) bypass-actor?
  (type bypass-actor-type)
  (id bypass-actor-id)
  (mode bypass-actor-mode))

(define-record-type <tool>
  (make-tool name security alerts) code-scanning-tool?
  (name code-scanning-tool-name)
  (security code-scanning-tool-security-alerts-threshold)
  (alerts code-scanning-tool-alerts-threshold))

;; One parameter a rule takes: the key a file writes, where GitHub keeps it,
;; what it takes, and what an unwritten key means.
(define-record-type <param>
  (make-param key field kind default)
  param?
  (key param-key)
  (field param-field)
  (kind param-kind)
  (default param-default))

;; One rule type: the word a file writes, the JSON name GitHub knows it by,
;; and the parameters it takes.
(define-record-type <rule-type>
  (make-rule-type type name params) rule-type?
  (type rule-type-type)
  (name rule-type-name)
  (params rule-type-params))

(define rule-types
  (list (make-rule-type 'creation "creation" '())
        (make-rule-type 'update "update"
                        (list (make-param 'update-allows-fetch-and-merge?
                                          "update_allows_fetch_and_merge"
                                          'boolean #f)))
        (make-rule-type 'deletion "deletion" '())
        (make-rule-type 'non-fast-forward "non_fast_forward" '())
        (make-rule-type 'required-linear-history "required_linear_history" '())
        (make-rule-type 'required-signatures "required_signatures" '())
        (make-rule-type 'required-status-checks "required_status_checks"
                        (list (make-param 'checks "required_status_checks"
                                          'objects #())
                              (make-param 'strict-required-status-checks-policy?
                                          "strict_required_status_checks_policy"
                                          'boolean #f)
                              (make-param 'do-not-enforce-on-create?
                                          "do_not_enforce_on_create"
                                          'boolean #f)))
        (make-rule-type 'pull-request "pull_request"
                        (list (make-param 'required-approving-review-count
                                          "required_approving_review_count"
                                          'count 0)
                              (make-param 'dismiss-stale-reviews-on-push?
                                          "dismiss_stale_reviews_on_push"
                                          'boolean #f)
                              (make-param 'require-code-owner-review?
                                          "require_code_owner_review"
                                          'boolean #f)
                              (make-param 'require-last-push-approval?
                                          "require_last_push_approval"
                                          'boolean #f)
                              (make-param 'required-review-thread-resolution?
                                          "required_review_thread_resolution"
                                          'boolean #f)
                              (make-param 'require-extra-approval-for-unattributed-changes?
                               "require_extra_approval_for_unattributed_changes"
                               'boolean #f)
                              (make-param 'allowed-merge-methods
                                          "allowed_merge_methods"
                                          'methods
                                          '(merge squash rebase))
                              (make-param 'required-reviewers
                                          "required_reviewers"
                                          'objects #())))
        (make-rule-type 'copilot-code-review "copilot_code_review"
                        (list (make-param 'review-on-push? "review_on_push"
                                          'boolean #f)
                              (make-param 'review-draft-pull-requests?
                                          "review_draft_pull_requests"
                                          'boolean #f)))
        (make-rule-type 'code-scanning "code_scanning"
                        (list (make-param 'tools "code_scanning_tools"
                                          'tools
                                          '())))
        (make-rule-type 'code-quality "code_quality"
                        (list (make-param 'severity "severity"
                                          'severity
                                          'errors)))))

;; The ceiling GitHub puts on a rule's approving review count.
(define maximum-reviews
  10)

;;; ERRORS

(define (fail template . arguments)
  "Raise an error naming this program, TEMPLATE formatted with ARGUMENTS."
  (error (apply format #f
                (string-append "gh-styr: " template) arguments)))

;;; WORDS

(define (word->json mapping word)
  "Return the JSON spelling MAPPING gives WORD."
  (or (assoc-ref mapping word)
      (fail "~s is not one of ~{~a~^, ~}" word
            (map car mapping))))

(define (word-check mapping what word)
  "Return WORD when MAPPING has it, else raise naming WHAT."
  (unless (assoc word mapping)
    (fail "~s takes ~{~a~^, ~}, got ~s" what
          (map car mapping) word)) word)

(define (json->word mapping spelling)
  "Return the word MAPPING gives SPELLING, or SPELLING when it has none.

A spelling this program does not know is reported as it arrived rather than
refused: a plan should show a change, not an error, when the forge has grown a
word this version has not read yet."
  (let ((pair (find (lambda (entry)
                      (equal? (cdr entry) spelling)) mapping)))
    (if pair
        (car pair) spelling)))

;;; CHECKING A FORM

(define (options->pairs options)
  "Return the keyword OPTIONS of a form as `(KEY . VALUE)' pairs."
  (let loop
    ((rest options)
     (pairs '()))
    (cond
      ((null? rest)
       (reverse pairs))
      ((keyword? (car rest))
       (when (null? (cdr rest))
         (fail "~s has no value"
               (car rest)))
       (let ((key (keyword->symbol (car rest))))
         (when (assoc key pairs)
           (fail "~s is written twice" key))
         (loop (cddr rest)
               (cons (cons key
                           (cadr rest)) pairs))))
      (else (fail "~s is not a keyword: every value is written as #:KEY VALUE"
             (car rest))))))

(define (check-patterns key value)
  "Return VALUE when it is a list of non-empty ref patterns, else raise."
  (unless (and (list? value)
               (every (lambda (pattern)
                        (and (string? pattern)
                             (not (string-null? pattern)))) value))
    (fail "~s takes a list of non-empty ref patterns, got ~s" key value))
  value)

(define (check-tool tool)
  "Return TOOL when it is a code scanning tool, else raise."
  (unless (code-scanning-tool? tool)
    (fail "rules take code-scanning-tool forms, got ~s" tool)) tool)

(define (check-objects key value)
  "Return VALUE when it is a JSON object or array this program passes through."
  (unless (or (vector? value)
              (list? value))
    (fail "~s takes a JSON value, got ~s" key value))
  value)

(define (json-object? value)
  "Return #t when VALUE is an alist of string keys, which JSON calls an object."
  (and (list? value)
       (pair? value)
       (every (lambda (pair)
                (and (pair? pair)
                     (string? (car pair)))) value)))

(define (json-shape value)
  "Return VALUE with the two spellings of a JSON array made one.

A file writes a list where GitHub reports an array; an object is an alist of
string keys and stays one, so an array is told from an object by what its
elements are."
  (cond
    ((vector? value)
     (list->vector (map json-shape (vector->list value))))
    ((json-object? value)
     (map (lambda (pair)
            (cons (car pair) (json-shape (cdr pair)))) value))
    ((list? value)
     (list->vector (map json-shape value)))
    (else value)))

(define (check-param param value)
  "Return VALUE checked against what PARAM takes."
  (let ((key (param-key param))
        (kind (param-kind param)))
    (case kind
      ((boolean)
       (unless (boolean? value)
         (fail "~s takes #t or #f, got ~s" key value)) value)
      ((count)
       (unless (and (integer? value)
                    (exact? value)
                    (>= value 0)
                    (<= value maximum-reviews))
         (fail "~s takes a count from 0 to ~a, got ~s" key maximum-reviews
               value)) value)
      ((methods)
       (unless (and (list? value)
                    (pair? value)
                    (every (lambda (method)
                             (memq method merge-methods)) value))
         (fail "~s takes a non-empty list of ~{~a~^, ~}, got ~s" key
               merge-methods value)) value)
      ((objects)
       (check-objects key value))
      ((tools)
       (unless (and (list? value)
                    (pair? value)
                    (every code-scanning-tool? value))
         (fail "~s takes a non-empty list of code-scanning-tool forms, got ~s"
          key value)) value)
      ((severity)
       (word-check severities key value))
      (else (fail "~s has no kind this program knows" key)))))

(define* (code-scanning-tool name
                             #:key (security-alerts-threshold 'high-or-higher)
                             (alerts-threshold 'errors))
  "Return the code scanning tool NAME, blocking on the thresholds it states.

The thresholds are GitHub's severity levels: `none`, `critical`,
`high_or_higher`, `medium_or_higher` or `all` for security alerts, and `none`,
`errors`, `errors_and_warnings` or `all` for the rest."
  (unless (and (string? name)
               (not (string-null? name)))
    (fail "a code scanning tool needs a name, got ~s" name))
  (word-check security-alert-thresholds
              'security-alerts-threshold security-alerts-threshold)
  (word-check alert-thresholds
              'alerts-threshold alerts-threshold)
  (make-tool name security-alerts-threshold alerts-threshold))

(define (rule-type-for type)
  "Return the rule type TYPE names, or #f when this program does not know it."
  (find (lambda (spec)
          (eq? (rule-type-type spec) type)) rule-types))

(define (rule-type-known? type)
  "Return #t when TYPE names a rule type this program manages."
  (and (rule-type-for type) #t))

(define* (ruleset-rule type
                       #:rest options)
  "Return the rule of TYPE, with the parameters written after it.

A parameter that is not written takes its GitHub default."
  (let ((spec (rule-type-for type)))
    (unless spec
      (fail "~s is not a rule type this program manages: ~{~a~^, ~}" type
            (map rule-type-type rule-types)))
    (let ((declared (options->pairs options)))
      (for-each (lambda (pair)
                  (unless (memq (car pair)
                                (map param-key
                                     (rule-type-params spec)))
                    (fail "~s is not a parameter of a ~s rule"
                          (car pair) type))) declared)
      (make-ruleset-rule type
                         (map (lambda (param)
                                (let ((pair (assoc (param-key param) declared)))
                                  (cons (param-key param)
                                        (if pair
                                            (check-param param
                                                         (cdr pair))
                                            (param-default param)))))
                              (rule-type-params spec))))))

(define* (bypass-actor type
                       #:optional id
                       #:key (mode 'always))
  "Return the actor of TYPE that may bypass a ruleset, and how.

`organization-admin' and `deploy-key' are not named by number, so ID may be
left out for them; every other type needs one."
  (word-check actor-types
              'bypass-actor type)
  (word-check bypass-modes
              'mode mode)
  (unless (or (memq type
                    '(organization-admin deploy-key))
              (and (integer? id)
                   (exact? id)
                   (> id 0)))
    (fail "a ~s bypass actor needs an actor id, got ~s" type id))
  (make-actor type
              (and (integer? id) id) mode))

(define (check-ruleset-rules rules)
  "Return RULES when it is a list of distinct rule forms, else raise."
  (unless (list? rules)
    (fail "rules takes a list of rule forms, got ~s" rules))
  (for-each (lambda (one)
              (unless (ruleset-rule? one)
                (fail "rules takes rule forms, got ~s" one))) rules)
  (let loop
    ((rest rules)
     (seen '()))
    (when (pair? rest)
      (let ((type (ruleset-rule-type (car rest))))
        (when (memq type seen)
          (fail "two ~s rules; one rule type is one rule" type))
        (loop (cdr rest)
              (cons type seen))))) rules)

(define (check-bypass-actors actors)
  "Return ACTORS when it is a list of bypass actor forms, else raise."
  (unless (list? actors)
    (fail "bypass-actors takes a list of bypass-actor forms, got ~s" actors))
  (for-each (lambda (one)
              (unless (bypass-actor? one)
                (fail "bypass-actors takes bypass-actor forms, got ~s" one)))
            actors) actors)

(define (option-or declared key default)
  "Return the value DECLARED gives KEY, or DEFAULT when it names none."
  (let ((pair (assoc key declared)))
    (if pair
        (cdr pair) default)))

(define* (ruleset name
                  #:rest options)
  "Return the ruleset NAME states, with the keys written after it.

A key that is not written takes its GitHub default: a ruleset that names no
ref protects the default branch, and one that names no rule states none,
because the endpoint replaces the whole ruleset in one request."
  (unless (and (string? name)
               (not (string-null? name)))
    (fail "a ruleset needs a name, got ~s" name))
  (let ((declared (options->pairs options)))
    (for-each (lambda (pair)
                (unless (memq (car pair)
                              '(enforcement target include exclude rules
                                            bypass-actors))
                  (fail "~s is not a ruleset key: ~{~a~^, ~}"
                        (car pair)
                        '(enforcement target include exclude rules
                                      bypass-actors)))) declared)
    (let ((enforcement (option-or declared
                                  'enforcement
                                  'active))
          (target (option-or declared
                             'target
                             'branch))
          (include (option-or declared
                              'include
                              '("~DEFAULT_BRANCH")))
          (exclude (option-or declared
                              'exclude
                              '()))
          (rules (option-or declared
                            'rules
                            '()))
          (bypass-actors (option-or declared
                                    'bypass-actors
                                    '())))
      (word-check enforcements
                  'enforcement enforcement)
      (word-check targets
                  'target target)
      (make-ruleset name
                    target
                    enforcement
                    (check-patterns 'include include)
                    (check-patterns 'exclude exclude)
                    (check-ruleset-rules rules)
                    (check-bypass-actors bypass-actors)))))

(define (check-rulesets rulesets)
  "Return RULESETS when it is a list of distinct ruleset declarations, else raise."
  (unless (list? rulesets)
    (fail "rulesets takes a list of ruleset forms, got ~s" rulesets))
  (for-each (lambda (one)
              (unless (ruleset? one)
                (fail "rulesets takes ruleset forms, got ~s" one))) rulesets)
  (let loop
    ((rest rulesets)
     (seen '()))
    (when (pair? rest)
      (let ((name (ruleset-name (car rest))))
        (when (member name seen)
          (fail "two rulesets named ~s; one ruleset has one declaration" name))
        (loop (cdr rest)
              (cons name seen))))) rulesets)

;;; WHAT THE FORGE REPORTS

(define (live-list value)
  "Return VALUE, a JSON array, as a list."
  (cond
    ((vector? value)
     (vector->list value))
    ((list? value)
     value)
    (else '())))

(define (path-ref path alist)
  "Return the value ALIST holds at PATH, or #f when it is not there."
  (if (null? path) alist
      (let ((pair (and (pair? alist)
                       (assoc (car path) alist))))
        (and pair
             (path-ref (cdr path)
                       (cdr pair))))))

(define (parameter-for type key)
  "Return the parameter descriptor of KEY in a TYPE rule, or #f."
  (let ((spec (rule-type-for type)))
    (and spec
         (find (lambda (one)
                 (eq? (param-key one) key))
               (rule-type-params spec)))))

(define (rule-parameter-kind rule key)
  "Return the kind of KEY among RULE's parameters, or #f when it has none.

`snapshot' reads a rule back out of the file it wrote, and a list of tools is
written as forms rather than as a quote."
  (let ((param (parameter-for (ruleset-rule-type rule) key)))
    (and param
         (param-kind param))))

(define (rule-parameter-equal? type key left right)
  "Return #t when two values of KEY, a parameter of a TYPE rule, are one value.

The allowed merge methods are a set: GitHub keeps its own order, so both lists
are sorted before they are compared.  A value passed through as it came is
compared in one JSON shape, so an empty list and an empty array -- which are
one answer a file and the forge spell two ways -- are the same value."
  (let ((param (parameter-for type key)))
    (cond
      ((and param
            (eq? (param-kind param) 'methods)
            (list? left)
            (list? right))
       (equal? (sort (map symbol->string left) string<?)
               (sort (map symbol->string right) string<?)))
      ((and param
            (eq? (param-kind param) 'objects))
       (equal? (json-shape left) (json-shape right)))
      (else (equal? left right)))))

(define (capture-tool live)
  "Return the code scanning tool LIVE reports."
  (let ((name (assoc-ref live "tool")))
    (if (and (string? name)
             (not (string-null? name)))
        (make-tool name
                   (json->word security-alert-thresholds
                               (assoc-ref live "security_alerts_threshold"))
                   (json->word alert-thresholds
                               (assoc-ref live "alerts_threshold"))) #f)))

(define (decode-param param live)
  "Return PARAM's value in LIVE, the parameters of one rule."
  (let ((raw (assoc-ref live
                        (param-field param))))
    (case (param-kind param)
      ((boolean)
       (eq? raw #t))
      ((count)
       (if (and (integer? raw)
                (>= raw 0)) raw 0))
      ((methods)
       (map (lambda (word)
              (string->symbol word))
            (live-list raw)))
      ((objects)
       (if (vector? raw) raw
           (or raw #())))
      ((tools)
       (filter code-scanning-tool?
               (map capture-tool
                    (live-list raw))))
      ((severity)
       (json->word severities raw))
      (else raw))))

(define (capture-rule live)
  "Return the rule LIVE reports, or #f when this program cannot state it."
  (let* ((spelling (assoc-ref live "type"))
         (spec (find (lambda (one)
                       (equal? (rule-type-name one) spelling)) rule-types)))
    (and spec
         (let ((parameters (or (assoc-ref live "parameters")
                               '())))
           (make-ruleset-rule (rule-type-type spec)
                              (map (lambda (param)
                                     (cons (param-key param)
                                           (decode-param param parameters)))
                                   (rule-type-params spec)))))))

(define (capture-actor live)
  "Return the bypass actor LIVE reports."
  (make-actor (json->word actor-types
                          (assoc-ref live "actor_type"))
              (assoc-ref live "actor_id")
              (json->word bypass-modes
                          (or (assoc-ref live "bypass_mode") "always"))))

(define (capture-ruleset live)
  "Return the declaration of the ruleset LIVE reports, or #f.

`#f' answers for a ruleset that carries a rule type this version cannot state:
a snapshot that wrote it would drop that rule, and a declaration the file does
not hold is a ruleset gh-styr leaves alone."
  (let* ((rules (map capture-rule
                     (live-list (assoc-ref live "rules"))))
         (ref-name (path-ref '("conditions" "ref_name") live)))
    (and (every ruleset-rule? rules)
         (make-ruleset (assoc-ref live "name")
                       (json->word targets
                                   (assoc-ref live "target"))
                       (json->word enforcements
                                   (assoc-ref live "enforcement"))
                       (filter string?
                               (live-list (assoc-ref ref-name "include")))
                       (filter string?
                               (live-list (assoc-ref ref-name "exclude")))
                       rules
                       (map capture-actor
                            (live-list (assoc-ref live "bypass_actors")))))))

;;; THE REQUEST

(define (param->json param value)
  "Return VALUE, the value of PARAM, as the JSON a request carries."
  (case (param-kind param)
    ((methods)
     (list->vector (map symbol->string value)))
    ((tools)
     (list->vector (map (lambda (tool)
                          (list (cons "tool"
                                      (code-scanning-tool-name tool))
                                (cons "security_alerts_threshold"
                                      (word->json security-alert-thresholds
                                                  (code-scanning-tool-security-alerts-threshold
                                                   tool)))
                                (cons "alerts_threshold"
                                      (word->json alert-thresholds
                                                  (code-scanning-tool-alerts-threshold
                                                   tool))))) value)))
        ((severity) (word->json severities value))
        ((objects) (json-shape value))
        (else value)))
    
    (define (rule-body rule)
  "Return RULE as the JSON object a request carries."
  (let* ((spec (rule-type-for (ruleset-rule-type rule)))
         (parameters (ruleset-rule-parameters rule)))
    (if (null? (rule-type-params spec))
        (list (cons "type"
                    (rule-type-name spec)))
        (list (cons "type"
                    (rule-type-name spec))
              (cons "parameters"
                    (map (lambda (param)
                           (cons (param-field param)
                                 (param->json param
                                              (assoc-ref parameters
                                                         (param-key param)))))
                         (rule-type-params spec)))))))

(define (actor-body actor)
  "Return ACTOR as the JSON object a request carries."
  (list (cons "actor_id"
              (or (bypass-actor-id actor)
                  'null))
        (cons "actor_type"
              (word->json actor-types
                          (bypass-actor-type actor)))
        (cons "bypass_mode"
              (word->json bypass-modes
                          (bypass-actor-mode actor)))))

(define (ruleset-body set)
  "Return the `POST' or `PUT' body that makes the forge hold SET."
  (list (cons "name"
              (ruleset-name set))
        (cons "target"
              (word->json targets
                          (ruleset-target set)))
        (cons "enforcement"
              (word->json enforcements
                          (ruleset-enforcement set)))
        (cons "conditions"
              (list (cons "ref_name"
                          (list (cons "include"
                                      (list->vector (ruleset-include set)))
                                (cons "exclude"
                                      (list->vector (ruleset-exclude set)))))))
        (cons "rules"
              (list->vector (map rule-body
                                 (ruleset-rules set))))
        (cons "bypass_actors"
              (list->vector (map actor-body
                                 (ruleset-bypass-actors set))))))
