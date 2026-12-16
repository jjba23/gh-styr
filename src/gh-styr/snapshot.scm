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
;; What does not come from `GET /repos/OWNER/NAME' is not read here either: a
;; topic list, the analysis switches, the branch protections and the rulesets
;; are appended by `declaration', because each of them comes from an endpoint of
;; its own.  An enum spelling GitHub has grown since this version read the table
;; is dropped, because a file stating it would be refused when it was loaded.

;;; Code:

(define-module (gh-styr snapshot)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 optargs)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (gh-styr branches)
  #:use-module (gh-styr rulesets)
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

(define* (declaration name live topics #:optional branches rulesets scanning)
  "Return the declaration of NAME: what LIVE reports, its TOPICS, its BRANCHES,
its RULESETS and the analysis switches SCANNING of `(KEY . VALUE)' pairs."
  (cons name
        (append (captured-settings live)
                (list (cons 'topics
                            (or topics
                                '())))
                (if (pair? scanning) scanning
                    '())
                (if (pair? branches)
                    (list (cons 'branches branches))
                    '())
                (if (pair? rulesets)
                    (list (cons 'rulesets rulesets))
                    '()))))

;;; WHAT A DECLARATION BECOMES

(define (written value)
  "Return VALUE as a file writes it, quoting what a reader would evaluate.

A keyword value is Scheme: `#:topics (\"guile\")' would call the list, so a
list and the symbol an enum decodes to are both written with a quote."
  (if (or (symbol? value)
          (list? value))
      (format #f "'~s" value)
      (format #f "~s" value)))

(define (branch-form-text branch)
  "Return BRANCH as a `branch' form, its options each on a line."
  (string-append (format #f "(branch ~s" (branch-name branch))
                 (apply string-append
                        (map (lambda (pair)
                               (format #f "~%        #:~a ~a"
                                       (car pair)
                                       (written (cdr pair))))
                             (branch-options branch))) ")"))

(define (indent-lines text spaces)
  "Return TEXT with every line prefixed by SPACES spaces."
  (string-join (map (lambda (line)
                      (string-append (make-string spaces #\space) line))
                    (string-split text #\newline)) "\n"))

(define (branches-text branches)
  "Return BRANCHES as the `(list ...)' a `#:branches' option carries."
  (string-append "(list\n"
                 (string-join (map (lambda (branch)
                                     (indent-lines (branch-form-text branch)
                                                   24))
                                   branches) "\n")
                 ")"))

;;; RULESETS

(define (tool-form-text tool)
  "Return TOOL as a `code-scanning-tool' form."
  (format #f
   "(code-scanning-tool ~s #:security-alerts-threshold '~a #:alerts-threshold '~a)"
   (code-scanning-tool-name tool)
   (code-scanning-tool-security-alerts-threshold tool)
   (code-scanning-tool-alerts-threshold tool)))

(define (parameter-written rule pair)
  "Return one parameter of RULE as the value a file writes.

A list of tools is written as forms, not as a quote: a record has no literal a
file could read back."
  (if (eq? (rule-parameter-kind rule
                                (car pair))
           'tools)
      (format #f "(list ~{~a~^ ~})"
              (map tool-form-text
                   (cdr pair)))
      (written (cdr pair))))

(define (rule-form-text rule)
  "Return RULE as a `ruleset-rule' form, its parameters each on a line."
  (string-append (format #f "(ruleset-rule '~a"
                         (ruleset-rule-type rule))
                 (apply string-append
                        (map (lambda (pair)
                               (format #f "~%  #:~a ~a"
                                       (car pair)
                                       (parameter-written rule pair)))
                             (ruleset-rule-parameters rule))) ")"))

(define (actor-form-text actor)
  "Return ACTOR as a `bypass-actor' form."
  (format #f "(bypass-actor '~a~a #:mode '~a)"
          (bypass-actor-type actor)
          (if (bypass-actor-id actor)
              (format #f " ~a"
                      (bypass-actor-id actor)) "")
          (bypass-actor-mode actor)))

;; Where a nested form sits inside a `ruleset' form: past the `#:key (list'
;; that opens it, so a ruleset reads as the nested thing it is.
(define rules-indent
  15)

(define actors-indent
  23)

(define (rules-form-text rules)
  "Return RULES as the `(list ...)' a `#:rules' option carries."
  (string-append "(list\n"
                 (string-join (map (lambda (rule)
                                     (indent-lines (rule-form-text rule)
                                                   rules-indent)) rules) "\n")
                 ")"))

(define (actors-form-text actors)
  "Return ACTORS as the `(list ...)' a `#:bypass-actors' option carries."
  (string-append "(list\n"
                 (string-join (map (lambda (actor)
                                     (indent-lines (actor-form-text actor)
                                                   actors-indent)) actors)
                              "\n") ")"))

(define (ruleset-form-text set)
  "Return SET as a `ruleset' form, its keys each on a line."
  (string-append (format #f "(ruleset ~s"
                         (ruleset-name set))
                 (format #f "~%  #:enforcement '~a"
                         (ruleset-enforcement set))
                 (format #f "~%  #:target '~a"
                         (ruleset-target set))
                 (format #f "~%  #:include ~a"
                         (written (ruleset-include set)))
                 (format #f "~%  #:exclude ~a"
                         (written (ruleset-exclude set)))
                 (format #f "~%  #:rules ~a"
                         (rules-form-text (ruleset-rules set)))
                 (format #f "~%  #:bypass-actors ~a"
                         (actors-form-text (ruleset-bypass-actors set)))
                 ")"))

(define (rulesets-text rulesets)
  "Return RULESETS as the `(list ...)' a `#:rulesets' option carries."
  (string-append "(list\n"
                 (string-join (map (lambda (set)
                                     (indent-lines (ruleset-form-text set) 24))
                                   rulesets) "\n") ")"))

(define (option-text pair)
  "Return one option of a `repository' form, the forms formatted apart."
  (cond
    ((eq? (car pair)
          'branches)
     (format #f "~%            #:branches ~a"
             (branches-text (cdr pair))))
    ((eq? (car pair)
          'rulesets)
     (format #f "~%            #:rulesets ~a"
             (rulesets-text (cdr pair))))
    (else (format #f "~%            #:~a ~a"
                  (car pair)
                  (written (cdr pair))))))

(define (declaration-text declaration)
  "Return the `repository' form for DECLARATION, a `(NAME . SETTINGS)' pair."
  (string-append (format #f "(repository ~s"
                         (car declaration))
                 (apply string-append
                        (map option-text (cdr declaration))) ")"))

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
