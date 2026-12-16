;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The three questions the program answers: what differs, change it, and does
;; anything differ.  They are the same two requests and the same comparison in
;; a different order, so they live together and differ only in what they do
;; with the answer.  `fetch' is that reading turned around: it writes the file
;; the other three would compare against.
;;
;; Each returns an exit status rather than exiting, because a status is what
;; the command line has to answer with and a procedure that exits cannot be
;; called twice.  `plan' and `apply' answer 0 when they did what they were
;; asked; `check' answers 1 when a repository drifted, which is what makes it a
;; gate in a pipeline.
;;
;; The work is split from the reporting: `repository-plan', `apply-changes!'
;; and `write-snapshot' are the data and the requests, and the GTK interface
;; calls the same three rather than growing a second implementation of them.

;;; Code:

(define-module (gh-styr commands)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (gh-styr branches)
  #:use-module (gh-styr config)
  #:use-module (gh-styr github)
  #:use-module (gh-styr plan)
  #:use-module (gh-styr pretty)
  #:use-module (gh-styr rulesets)
  #:use-module (gh-styr scanning)
  #:use-module (gh-styr snapshot)
  #:export (select-repositories
                   repository-plan
                   apply-changes!
                   apply-repository!
                   write-snapshot
                   plan-config
                   apply-config
                   check-config
                   snapshot-config))

(define (select-repositories repositories pattern)
  "Return the repositories of REPOSITORIES PATTERN selects.

An empty PATTERN selects every one.  A pattern that matches none is an error
naming the pattern, because a run that meant to check one repository and
silently checked none would pass."
  (let ((selected (filter-repositories repositories (or pattern ""))))
    (when (and (not (string-null? (or pattern "")))
               (null? selected))
      (error (format #f "gh-styr: no repository matches ~s" pattern)))
    selected))

(define (configured-repositories config pattern)
  "Return the repositories CONFIG declares that PATTERN selects."
  (select-repositories (load-config config) pattern))

(define (repository-plan repository)
  "Return the changes REPOSITORY needs, from the questions a plan asks.

Only what the file declares is asked about: a repository whose file names no
analysis switch and no ruleset costs the same requests it did before there
were any."
  (let* ((name (repository-name repository))
         (scanning (repository-scanning repository))
         (rulesets (repository-rulesets repository)))
    (append (plan-changes (repository-settings repository)
                          (repository-state name)
                          (repository-topics name))
            (if (pair? scanning)
                (scanning-changes scanning
                                  (code-scanning-setup name)
                                  (ai-scan name))
                '())
            (if (pair? rulesets)
                (let ((live (repository-ruleset-list name)))
                  (append-map (lambda (set)
                                (ruleset-changes set live)) rulesets))
                '())
            (append-map (lambda (branch)
                          (branch-changes branch
                                          (branch-protection
                                           name (branch-name branch))))
                        (repository-branches repository)))))

(define (report config command pattern)
  "Print the difference every selected repository has, and count the drifting.

One line per repository, so a file of sixty reads as sixty answers, and a
summary line at the end, so a pipeline's log has a number in it."
  (display (banner command))
  (let loop
    ((repositories (configured-repositories config pattern))
     (counted 0)
     (changed 0)
     (drifting 0))
    (if (null? repositories)
        (begin
          (display (plan-summary counted changed drifting)) drifting)
        (let* ((repository (car repositories))
               (changes (repository-plan repository)))
          (display (plan-block (repository-name repository) changes))
          (loop (cdr repositories)
                (+ counted 1)
                (+ changed
                   (length changes))
                (if (null? changes) drifting
                    (+ drifting 1)))))))

(define* (plan-config config #:optional pattern)
  "Print what `apply' would change for PATTERN, and change nothing."
  (report config "plan" pattern) 0)

(define (apply-changes! name changes)
  "Send CHANGES for NAME, and return #t when a request was sent.

A repository with no difference sends nothing at all, which is what makes a
run over sixty repositories in order two questions each and a write only to
the ones that drifted.  Branch protection changes travel as their own request
per branch, and `apply-repository!' sends those."
  (let ((body (changes->patch-body changes))
        (topics (changes->topics changes)))
    (if (and (null? body)
             (not topics))
        #f
        (begin
          (when (pair? body)
            (patch-repository! name body))
          (when topics
            (put-topics! name topics))
          #t))))

(define (branch-drifted? branch changes)
  "Return #t when CHANGES carry a protection difference for BRANCH."
  (not (null? (filter (lambda (change)
                        (branch-change? branch change)) changes))))

(define (scanning-bodies changes endpoint)
  "Return the `(FIELD . WORD)' pairs ENDPOINT is asked to write.

The two AI Scan switches share one endpoint, so they travel together in one
request: a request that enables `pr_scan' and disables `repository_scan' says
both, rather than half a change."
  (filter-map (lambda (change)
                (and (eq? (scanning-endpoint (change-key change)) endpoint)
                     (scanning-write (change-key change)
                                     (change-to change)))) changes))

(define (apply-scanning! name changes)
  "Send the analysis switches CHANGES ask for, one request per endpoint."
  (let* ((asked (filter (lambda (change)
                          (scanning-key? (change-key change))) changes))
         (codeql (scanning-bodies asked
                                  'codeql))
         (ai (scanning-bodies asked
                              'ai-scan)))
    (when (pair? codeql)
      (put-code-scanning-setup! name codeql))
    (when (pair? ai)
      (put-ai-scan! name ai))
    (or (pair? codeql)
        (pair? ai))))

(define (ruleset-drifted? set changes)
  "Return #t when CHANGES carry a difference for the ruleset SET."
  (not (null? (filter (lambda (change)
                        (ruleset-change? set change)) changes))))

(define (live-ruleset-id live name)
  "Return the id of the live ruleset called NAME, or #f when there is none."
  (let ((found (find (lambda (one)
                       (equal? (assoc-ref one "name") name)) live)))
    (and found
         (assoc-ref found "id"))))

(define (apply-rulesets! repository changes)
  "Send every ruleset CHANGES ask for, and return #t when a request was sent.

A ruleset the forge already holds is replaced by its id; one it does not hold
yet is created, because `plan' reported it as missing."
  (let* ((name (repository-name repository))
         (drifted (filter (lambda (set)
                            (ruleset-drifted? set changes))
                          (repository-rulesets repository))))
    (when (pair? drifted)
      (let ((live (repository-ruleset-list name)))
        (for-each (lambda (set)
                    (let ((id (live-ruleset-id live
                                               (ruleset-name set))))
                      (if id
                          (put-ruleset! name id
                                        (ruleset-body set))
                          (post-ruleset! name
                                         (ruleset-body set))))) drifted)))
    (pair? drifted)))

(define (apply-repository! repository changes)
  "Send every change CHANGES asks for in REPOSITORY.

A branch that drifted gets one `PUT' of its whole protection, built from its
declaration, because that is the shape the endpoint takes.  The analysis
switches and the rulesets travel on their own endpoints, one request each."
  (let* ((name (repository-name repository))
         (flat (apply-changes! name changes))
         (scanning (apply-scanning! name changes))
         (rulesets (apply-rulesets! repository changes))
         (branches (filter (lambda (branch)
                             (branch-drifted? branch changes))
                           (repository-branches repository))))
    (for-each (lambda (branch)
                (put-branch-protection! name (branch-name branch)
                                        (branch-protection-body branch)))
              branches)
    (if (or (pair? branches) scanning rulesets) #t flat)))

(define* (apply-config config #:optional pattern)
  "Send every difference the file asks for in PATTERN, and report what was sent."
  (display (banner "apply"))
  (let loop
    ((repositories (configured-repositories config pattern))
     (counted 0)
     (changed 0))
    (if (null? repositories)
        (begin
          (display (apply-summary counted changed)) 0)
        (let* ((repository (car repositories))
               (name (repository-name repository))
               (changes (repository-plan repository)))
          (apply-repository! repository changes)
          (display (apply-block name changes))
          (loop (cdr repositories)
                (+ counted 1)
                (if (null? changes) changed
                    (+ changed 1)))))))

(define* (check-config config #:optional pattern)
  "Print the difference for PATTERN, and answer 1 when anything drifted."
  (if (zero? (report config "check" pattern)) 0 1))

(define (capture-rulesets name)
  "Return the rulesets of NAME as declarations a file can write.

A ruleset carrying a rule this version cannot state is left out rather than
written short: a declaration that dropped a rule would `PUT' the forge back
without it."
  (filter-map capture-ruleset
              (repository-ruleset-list name)))

(define (capture-scanning name)
  "Return the analysis switches of NAME, as `(KEY . VALUE)' pairs."
  (let ((codeql (code-scanning-setup name))
        (ai (ai-scan name)))
    (map (lambda (key)
           (cons key
                 (scanning-answer key codeql ai)))
         '(codeql? ai-scan? ai-repository-scan?))))

(define (write-snapshot output force?)
  "Write every repository this account can see to OUTPUT, and return the count.

The file is one `repository' form per repository, with every setting the forge
reports, the topics of their own endpoint, the analysis switches and the
rulesets they hold, so loading it and planning over it finds nothing to change.
An existing OUTPUT is refused unless FORCE? is true: a first run writes a file
a person then edits, and a snapshot that wrote over it silently would throw
those edits away."
  (when (and (not force?)
             (file-exists? output))
    (error (format #f
            "gh-styr: ~a is already there; pass --force to write over it"
            output)))
  (let ((repositories (all-repositories)))
    (when (null? repositories)
      (error "gh-styr: the token sees no repository; nothing was written"))
    (let ((declarations (map (lambda (repository)
                               (let ((name (assoc-ref repository "full_name")))
                                 ;; The listing leaves out the merge settings,
                                 ;; the protected branches, the analysis and the
                                 ;; rulesets, so each repository is asked for
                                 ;; the answer a plan compares against.
                                 (declaration
                                  name
                                  (repository-state name)
                                  (repository-topics name)
                                  (map (lambda (entry)
                                         (capture-branch (car entry)
                                                         (cdr entry)))
                                       (protected-branches name))
                                  (capture-rulesets name)
                                  (capture-scanning name))))
                             repositories)))
      (call-with-output-file output
        (lambda (port)
          (display (snapshot-text declarations) port)))
      (length declarations))))

(define (snapshot-config output force?)
  "Write every repository this account can see to OUTPUT, as a configuration."
  (display (banner "fetch"))
  (display (fetch-summary (write-snapshot output force?) output)) 0)
