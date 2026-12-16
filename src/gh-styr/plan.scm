;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The difference between what a file declares and what the forge holds, and
;; the request that closes it.
;;
;; Everything here is a pure function of what the file declares and what the
;; forge answered for it: the settings, the topics, the analysis switches, the
;; rulesets and the branch protections.  Nothing is read, nothing is sent, and
;; nothing is logged -- which is what lets `plan' print the same difference that
;; `apply' sends, and lets a spec assert on both without a network.
;;
;; Two comparisons are worth stating because both are easy to get wrong.  A
;; key the answer omits is not a key to skip: it is a key the forge has off,
;; has empty, or has not set, and a file that declares it wants it otherwise.
;; Topics, on the other hand, are a set: GitHub keeps its own order, so both
;; sides are sorted before they are compared and a reordered file is not a
;; change.

;;; Code:

(define-module (gh-styr plan)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  #:use-module (gh-styr branches)
  #:use-module (gh-styr rulesets)
  #:use-module (gh-styr scanning)
  #:use-module (gh-styr settings)
  #:export (change? change-key
                    change-from
                    change-to
                    plan-changes
                    branch-changes
                    branch-change?
                    scanning-changes
                    ruleset-changes
                    ruleset-change?
                    plan-text
                    shown
                    changes->patch-body
                    changes->topics))

;; One setting that differs: what the file asks for, and what is there.
(define-record-type <change>
  (make-change key from to) change?
  (key change-key)
  (from change-from)
  (to change-to))

;;; COMPARING

(define (setting-changes declared live)
  "Return the settings DECLARED asks for that LIVE does not already say.

The table's order decides the order of the answer, so two runs over two
repositories print changes the same way."
  (fold-right (lambda (setting result)
                (let ((pair (assoc (setting-key setting) declared)))
                  (cond
                    ((or (not pair)
                         ;; Topics are read off their own endpoint, so they are
                         ;; compared by `topics-changes' and listed last.
                         (eq? (setting-kind setting)
                              'topics))
                     result)
                    (else (let ((wanted (cdr pair))
                                (held (decode-setting setting live)))
                            (if (equal? wanted held) result
                                (cons (make-change (setting-key setting) held
                                                   wanted) result)))))))
              '() settings))

(define (sorted strings)
  "Return STRINGS sorted, so two orders of one set compare equal."
  (sort (append strings
                '()) string<?))

(define (topics-changes declared live-topics)
  "Return the change DECLARED asks for in the topics LIVE has, or `()'."
  (let ((pair (assoc 'topics declared)))
    (if (not pair)
        '()
        (let ((wanted (cdr pair))
              (held (or live-topics
                        '())))
          (if (equal? (sorted wanted)
                      (sorted held))
              '()
              (list (make-change 'topics held wanted)))))))

(define (plan-changes declared live live-topics)
  "Return every change DECLARED needs, given the forge's LIVE settings.

DECLARED is a configuration's settings as `expand-settings' returned them, LIVE
is the answer `GET /repos/OWNER/NAME' gave, and LIVE-TOPICS is the answer the
topics endpoint gave.  A setting the file does not name is not compared."
  (append (setting-changes declared live)
          (topics-changes declared live-topics)))

;;; BRANCH PROTECTION

(define (branch-change-key branch key)
  "Return the change key for the branch setting KEY on BRANCH.

The key carries the branch name so a plan of a repository with several
protected branches reads as one list, and a change names both the branch and
the setting it is about."
  (string->symbol (format #f "branch ~a: ~a" (branch-name branch) key)))

(define (branch-change? branch change)
  "Return #t when CHANGE is about BRANCH's protection."
  (string-prefix? (format #f "branch ~a: " (branch-name branch))
                  (symbol->string (change-key change))))

(define (branch-changes branch live)
  "Return every change BRANCH's declaration needs, given its LIVE protection.

LIVE is the answer `GET .../branches/BRANCH/protection' gave, or `#f' when the
branch is not protected.  A branch form states its whole protection, so every
key is compared, an unwritten one against its GitHub default."
  (let ((live-options (branch-live-options live)))
    (filter-map (lambda (pair)
                  (let ((key (car pair))
                        (wanted (cdr pair))
                        (held (let ((live-pair (assoc (car pair)
                                                      live-options)))
                                (if live-pair
                                    (cdr live-pair)
                                    '()))))
                    (if (branch-option-equal? key held wanted)
                        #f
                        (make-change (branch-change-key branch key)
                                     held wanted))))
                (branch-options branch))))

;;; THE ANALYSIS AND THE RULESETS

(define (scanning-changes declared codeql-answer ai-answer)
  "Return every change the analysis switches DECLARED ask for.

DECLARED is the `(KEY . VALUE)' pairs the file wrote: a switch the file does
not name is not compared, and CODEQL-ANSWER and AI-ANSWER are what the two
endpoints the switches live on answered."
  (filter-map (lambda (pair)
                (let ((wanted (cdr pair))
                      (held (scanning-answer (car pair) codeql-answer
                                             ai-answer)))
                  (if (eq? held wanted) #f
                      (make-change (car pair) held wanted)))) declared))

(define (ruleset-change-key set field)
  "Return the change key for FIELD of the ruleset SET."
  (string->symbol (format #f "ruleset ~a: ~a"
                          (ruleset-name set) field)))

(define (ruleset-change? set change)
  "Return #t when CHANGE is about the ruleset SET."
  (string-prefix? (format #f "ruleset ~a: "
                          (ruleset-name set))
                  (symbol->string (change-key change))))

(define (sorted-words values)
  "Return VALUES, as text, sorted so two orders of one set compare equal."
  (sort (map (lambda (value)
               (format #f "~a" value)) values) string<?))

(define (field-change set field held wanted)
  "Return the change FIELD of SET needs, or `()' when the two agree."
  (if (equal? held wanted)
      '()
      (list (make-change (ruleset-change-key set field) held wanted))))

(define (set-change set field held wanted)
  "Return the change the set FIELD of SET needs, or `()' when they agree.

The ref patterns, the merge methods and the bypass actors are sets: GitHub
keeps its own order, so both sides are sorted before they are compared."
  (if (equal? (sorted-words held)
              (sorted-words wanted))
      '()
      (list (make-change (ruleset-change-key set field) held wanted))))

(define (actor-words actors)
  "Return ACTORS as the words a set comparison of two actor lists needs."
  (map (lambda (actor)
         (format #f "~a ~a ~a"
                 (bypass-actor-type actor)
                 (bypass-actor-id actor)
                 (bypass-actor-mode actor))) actors))

(define (rule-presence-key set type)
  "Return the change key for the presence of the rule TYPE in SET."
  (ruleset-change-key set
                      (format #f "rule ~a" type)))

(define (rule-parameter-key set type key)
  "Return the change key for the parameter KEY of the rule TYPE in SET."
  (ruleset-change-key set
                      (format #f "rule ~a ~a" type key)))

(define (rule-of rules type)
  "Return the rule of TYPE in RULES, or #f."
  (find (lambda (rule)
          (eq? (ruleset-rule-type rule) type)) rules))

(define (parameter-changes set type held wanted)
  "Return the changes that make the rule of TYPE in HELD what WANTED says.

WANTED is compared parameter by parameter, because the endpoint replaces the
rule whole and a parameter that differs is the whole of the difference."
  (filter-map (lambda (pair)
                (let ((key (car pair))
                      (wanted-value (cdr pair))
                      (held-value (assoc-ref (ruleset-rule-parameters held)
                                             (car pair))))
                  (if (rule-parameter-equal? type key held-value wanted-value)
                      #f
                      (make-change (rule-parameter-key set type key)
                                   held-value wanted-value))))
              (ruleset-rule-parameters wanted)))

(define (rules-changes set held wanted)
  "Return the changes the rules of HELD need to become the rules of WANTED.

A rule one side has and the other does not is one change; a rule both have is
compared parameter by parameter."
  (append-map (lambda (type)
                (let ((held-rule (rule-of held type))
                      (wanted-rule (rule-of wanted type)))
                  (cond
                    ((and (not held-rule) wanted-rule)
                     (list (make-change (rule-presence-key set type) #f #t)))
                    ((and held-rule
                          (not wanted-rule))
                     (list (make-change (rule-presence-key set type) #t #f)))
                    (else (parameter-changes set type held-rule wanted-rule)))))
              (delete-duplicates (append (map ruleset-rule-type held)
                                         (map ruleset-rule-type wanted)))))

(define (ruleset-changes set live)
  "Return every change SET needs, given the LIVE rulesets the forge reports.

LIVE is what `GET /repos/OWNER/NAME/rulesets/ID' answered for each ruleset of
the repository.  A ruleset the file does not name is not compared; a ruleset
the forge does not hold is one change, because `apply' creates it; and a live
ruleset carrying a rule this version cannot state is reported as one change
rather than compared rule by rule."
  (let ((held (find (lambda (one)
                      (equal? (assoc-ref one "name")
                              (ruleset-name set))) live)))
    (cond
      ((not held)
       (list (make-change (ruleset-change-key set
                                              'present) #f #t)))
      ((not (capture-ruleset held))
       (list (make-change (ruleset-change-key set
                                              'rules)
                          'unknown
                          'declared)))
      (else (let ((decoded (capture-ruleset held)))
              (append (field-change set
                                    'enforcement
                                    (ruleset-enforcement decoded)
                                    (ruleset-enforcement set))
                      (field-change set
                                    'target
                                    (ruleset-target decoded)
                                    (ruleset-target set))
                      (set-change set
                                  'include
                                  (ruleset-include decoded)
                                  (ruleset-include set))
                      (set-change set
                                  'exclude
                                  (ruleset-exclude decoded)
                                  (ruleset-exclude set))
                      (set-change set
                                  'bypass-actors
                                  (actor-words (ruleset-bypass-actors decoded))
                                  (actor-words (ruleset-bypass-actors set)))
                      (rules-changes set
                                     (ruleset-rules decoded)
                                     (ruleset-rules set))))))))

;;; THE REQUEST

(define (assoc-set alist key value)
  "Return ALIST with KEY set to VALUE, replacing any pair already there."
  (cons (cons key value)
        (filter (lambda (pair)
                  (not (equal? (car pair) key))) alist)))

(define (body-set body path value)
  "Return the request BODY with VALUE set at PATH, nesting as it goes."
  (if (null? (cdr path))
      (assoc-set body
                 (car path) value)
      (let ((nested (or (assoc-ref body
                                   (car path))
                        '())))
        (assoc-set body
                   (car path)
                   (body-set nested
                             (cdr path) value)))))

(define (changes->patch-body changes)
  "Return the `PATCH' body CHANGES ask for, or `()' when none of them is one.

Topics are not in it: a topic change is a `PUT' on an endpoint of its own, and
`changes->topics' carries it.  Neither are branch protection changes, which
travel as their own request per branch."
  (fold (lambda (change body)
          (let ((setting (setting-for (change-key change))))
            (if (or (eq? (change-key change)
                         'topics)
                    (not setting))
                body
                (let ((encoded (encode-setting setting
                                               (change-to change))))
                  (body-set body
                            (car encoded)
                            (cdr encoded))))))
        '() changes))

(define (changes->topics changes)
  "Return the topics CHANGES ask for, or `#f' when the topics are not touched."
  (let ((change (find (lambda (change)
                        (eq? (change-key change)
                             'topics)) changes)))
    (and change
         (change-to change))))

;;; WHAT A PERSON READS

(define (shown value)
  "Return VALUE as a plan writes it: strings quoted, lists as they are."
  (cond
    ((eq? value #t)
     "#t")
    ((eq? value #f)
     "#f")
    ((string? value)
     (format #f "\"~a\"" value))
    ((list? value)
     (format #f "(~{~a~^ ~})"
             (map shown value)))
    (else (format #f "~a" value))))

(define (plan-text name changes)
  "Return the difference CHANGES make to NAME, as lines a person reads."
  (if (null? changes)
      (format #f "~a: no drift~%" name)
      (string-append (format #f "~a~%" name)
                     (apply string-append
                            (map (lambda (change)
                                   (format #f "  ~a: ~a -> ~a~%"
                                           (change-key change)
                                           (shown (change-from change))
                                           (shown (change-to change))))
                                 changes)))))
