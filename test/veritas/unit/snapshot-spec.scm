;; gh-styr --- test: veritas/unit/snapshot-spec
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (veritas unit snapshot-spec)
  #:use-module (gh-styr branches)
  #:use-module (gh-styr commands)
  #:use-module (gh-styr config)
  #:use-module (gh-styr github)
  #:use-module (gh-styr plan)
  #:use-module (gh-styr rulesets)
  #:use-module (gh-styr scanning)
  #:use-module (gh-styr settings)
  #:use-module (gh-styr snapshot)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (json)
  #:use-module (srfi srfi-1)
  #:use-module (veritas all))

;;; CONSTANTS

;; A scratch directory of this run's own, so two runs never read each other's
;; requests and nothing is written into the tree.
(define SCRATCH
  (format #f "/tmp/gh-styr-snapshot-~a-~a"
          (getpid)
          (cdr (gettimeofday))))

(define FAKE-GH
  "test/fixtures/fake-gh/gh")

;; The answer the fake `gh' gives to `GET /repos/OWNER/NAME', read from the
;; file it prints, so the capture is tested against the same answer a run gets.
(define LIVE
  (call-with-input-file "test/fixtures/fake-gh/repo.json"
    (lambda (port)
      (json-string->scm (get-string-all port)))))

(define TOPICS
  '("scheme" "guile"))

;; The answer `GET .../branches/trunk/protection' gives in the fixture.
(define PROTECTION
  (call-with-input-file "test/fixtures/fake-gh/branch-protection.json"
    (lambda (port)
      (json-string->scm (get-string-all port)))))

;; The answer `GET .../rulesets/ID' gives in the fixture, and the analysis
;; answers the two endpoints give.
(define RULESET
  (call-with-input-file "test/fixtures/fake-gh/ruleset.json"
    (lambda (port)
      (json-string->scm (get-string-all port)))))

(define CODEQL-ON
  '(("state" . "configured")))

(define AI-OFF
  '(("pr_scan" . "disabled") ("repository_scan" . "disabled")))

;;; HELPERS

(define (scratch-file name)
  "Return the path of NAME in this run's scratch directory."
  (format #f "~a/~a" SCRATCH name))

(define (read-file path)
  "Return the whole of PATH."
  (call-with-input-file path
    get-string-all))

(define (with-field alist field value)
  "Return ALIST with FIELD set to VALUE, replacing any pair already there."
  (cons (cons field value)
        (filter (lambda (pair)
                  (not (equal? (car pair) field))) alist)))

;;; GENERATORS

(define (one-of choices)
  "Return a generator that picks one of CHOICES at random."
  (lambda (rand)
    (list-ref choices
              (random (length choices) rand))))

(define (string-generator)
  "Return a generator of the values a description or a homepage takes.

A field is cleared by `#f' or by the empty string, so both are drawn often
enough to be tried, and the rest are printable ASCII -- quotes included, since
a value that has to survive a JSON body and a printed file is the interesting
one."
  (lambda (rand)
    (case (random 3 rand)
      ((0)
       #f)
      ((1)
       "")
      (else (list->string (map (lambda (i)
                                 (integer->char (+ 32
                                                   (random 95 rand))))
                               (iota (random 8 rand))))))))

(define (value-generator kind)
  "Return a generator of values a setting of KIND takes, or #f for no generator."
  (case kind
    ((boolean status)
     (generate-boolean))
    ((string)
     (string-generator))
    ((squash-title)
     (one-of (map car squash-merge-commit-titles)))
    ((merge-message)
     (one-of (map car merge-commit-messages)))
    (else #f)))

(define (declaration-generator)
  "Return a generator of declarations: any subset of the managed settings.

Every key of the table is a candidate, so a setting added later is covered
without naming it here; the topics are not, because they travel on an endpoint
of their own.  The two enum settings are always declared, because GitHub always
reports a word for them, so the answer a declaration is applied to is one a real
read could have given."
  (lambda (rand)
    (filter-map (lambda (setting)
                  (let ((kind (setting-kind setting))
                        (generator (value-generator (setting-kind setting))))
                    (and generator
                         (or (memq kind
                                   '(squash-title merge-message))
                             (= 1
                                (random 2 rand)))
                         (cons (setting-key setting)
                               (generator rand))))) settings)))

;;; HELPERS

(define (live-after-apply declared)
  "Return the answer the forge would give had DECLARED been applied.

`apply' sends the patch body a plan builds, so the body of a declaration against
an answer that says nothing is the answer the next read returns, once GitHub has
taken it."
  (changes->patch-body (plan-changes (expand-settings declared)
                                     '()
                                     '())))

;;; SUITES

(define capture-suite
  (suite "What a live repository says, as settings a file can declare"
         (test "every setting the answer carries is captured"
               (let ((pairs (captured-settings LIVE)))
                 (assert-equal #:expect
                  "Declarative GitHub repository configuration in GNU Guile Scheme"
                  #:got (assoc-ref pairs
                                   'description))
                 (assert-eq #:expect #f
                            #:got (assoc-ref pairs
                                             'has-wiki?))
                 (assert-eq #:expect #t
                            #:got (assoc-ref pairs
                                             'has-issues?))
                 (assert-eq #:expect 'pr-title
                            #:got (assoc-ref pairs
                                             'squash-merge-commit-title))))
         (test
          "the topics are not a setting: they have an endpoint of their own"
          (assert-false (assoc 'topics
                               (captured-settings LIVE))))
         (test "an enum word this program cannot write is left out"
               ;; LIVE with a spelling GitHub has grown since: the value is
               ;; reported as it arrived, which a declaration would refuse.
               (let ((pairs (captured-settings (with-field LIVE
                                                "squash_merge_commit_title"
                                                "BRAND_NEW"))))
                 (assert-false (assoc 'squash-merge-commit-title pairs)
                               #:name
                               "a value no file could declare is not written")))))

(define text-suite
  (suite "The file a snapshot writes"
         (test "one repository form, its settings stated, the topics last"
               (let ((text (declaration-text (declaration "jjba23/gh-styr"
                                                          LIVE TOPICS))))
                 (assert-contains #:expect text
                                  #:got "(repository \"jjba23/gh-styr\"")
                 (assert-contains #:expect text
                                  #:got "#:has-wiki? #f")
                 (assert-contains #:expect text
                                  #:got
                                  "#:squash-merge-commit-title 'pr-title")
                 (assert-contains #:expect text
                                  #:got "#:topics '(\"scheme\" \"guile\")")))
         (test "the whole document is a configuration a user can run"
               (let ((text (snapshot-text (list (declaration "jjba23/gh-styr"
                                                             LIVE TOPICS)))))
                 (assert-contains #:expect text
                                  #:got "(use-modules (gh-styr config))")
                 (assert-contains #:expect text
                                  #:got "(repos!")
                 (assert-contains #:expect text
                                  #:got "#:description")))
         (test "a protected branch is written as a branch form"
               (let* ((trunk (capture-branch "trunk" PROTECTION))
                      (text (declaration-text
                             (declaration "jjba23/gh-styr" LIVE TOPICS
                                         (list trunk)))))
                 (assert-contains #:expect text
                                  #:got "#:branches (list")
                 (assert-contains #:expect text
                                  #:got "(branch \"trunk\"")
                 (assert-contains #:expect text
                                  #:got "#:required-checks '(\"ci/test\")")
                 (assert-contains #:expect text
                                  #:got "#:allow-fork-syncing? #f")))))

(define round-trip-suite
  (suite "A snapshot is a file gh-styr reads back with nothing to change"
         (test "the file a plan finds no drift in"
               (let ((path (scratch-file "round-trip.scm")))
                 (call-with-output-file path
                   (lambda (port)
                     (display (snapshot-text (list (declaration
                                                    "jjba23/gh-styr" LIVE
                                                    TOPICS))) port)))
                 (let ((repositories (load-config path)))
                   (assert-equal #:expect 1
                                 #:got (length repositories))
                   (assert-equal #:expect "jjba23/gh-styr"
                                 #:got (repository-name (car repositories)))
                   (assert-equal #:expect '()
                                 #:got (plan-changes (repository-settings (car
                                                                           repositories))
                                                     LIVE TOPICS)))))
         (test "a snapshot with a protected branch plans clean"
               (let* ((path (scratch-file "branch-round-trip.scm"))
                      (trunk (capture-branch "trunk" PROTECTION)))
                 (call-with-output-file path
                   (lambda (port)
                     (display (snapshot-text
                               (list (declaration "jjba23/gh-styr" LIVE TOPICS
                                                  (list trunk))))
                              port)))
                 (let* ((repositories (load-config path))
                        (branches (repository-branches (car repositories))))
                   (assert-equal #:expect 1
                                 #:got (length branches))
                   (assert-equal #:expect "trunk"
                                 #:got (branch-name (car branches)))
                   (assert-equal #:expect '()
                                 #:got (branch-changes (car branches)
                                                       PROTECTION)))))))

(define symmetry-suite
  (suite "A declaration, applied and captured again"
         (property "a capture keeps every value the file declared"
                   #:generators (list (declaration-generator))
                   #:runs 200
                   #:thunk (lambda (declared)
                             (let ((captured (captured-settings (live-after-apply
                                                                 declared))))
                               (assert-true (every (lambda (pair)
                                                     (equal? (assoc (car pair)
                                                                    captured)
                                                             pair))
                                                   (expand-settings declared))
                                #:name "no key comes back with another value"))))
         (property "a capture states every setting the table manages"
                   #:generators (list (declaration-generator))
                   #:runs 50
                   #:thunk (lambda (declared)
                             (assert-true (equal? (map car
                                                       (captured-settings (live-after-apply
                                                                           declared)))
                                                  (map setting-key
                                                       (remove (lambda (setting)
                                                                 (eq? (setting-kind
                                                                       setting)
                                                                      'topics))
                                                               settings)))
                              #:name
                              "nothing is left to a default a reader cannot see")))
         (property "a plan over the captured answer finds no drift"
                   #:generators (list (declaration-generator))
                   #:runs 200
                   #:thunk (lambda (declared)
                             (assert-equal #:expect '()
                                           #:got (plan-changes (expand-settings
                                                                declared)
                                                               (live-after-apply
                                                                declared)
                                                               '()))))))

(define fetch-suite
  (suite "Fetching the account"
         (test "every repository the token sees is written to one file"
               (let ((out (scratch-file "account.scm")))
                 (assert-equal #:expect 0
                               #:got (snapshot-config out #f))
                 (assert-true (file-exists? out))
                 (assert-contains #:expect (read-file out)
                                  #:got "(repository \"jjba23/gh-styr\"")
                 (assert-contains #:expect (read-file out)
                  #:got "#:allow-merge-commit? #t"
                  #:name
                  "a setting the listing leaves out comes from the repository itself")
                 (assert-contains #:expect (read-file out)
                  #:got "#:branches (list"
                  #:name "a protected branch is written as a branch form")
                 (assert-equal #:expect 1
                               #:got (length (load-config out)))
                 (assert-equal #:expect 1
                               #:got (length (repository-branches
                                              (car (load-config out))))
                               #:name "the captured branch is declared")))
         (test "an existing file is not written over without --force"
               (let ((out (scratch-file "edited.scm")))
                 (call-with-output-file out
                   (lambda (port)
                     (display ";; mine\n" port)))
                 (assert-error (lambda ()
                                 (snapshot-config out #f))
                  #:name
                  "a snapshot never silently replaces a file a person edited")
                 (assert-equal #:expect ";; mine\n"
                               #:got (read-file out)
                               #:name "the file is left as it was")
                 (assert-equal #:expect 0
                               #:got (snapshot-config out #t))
                 (assert-contains #:expect (read-file out)
                                  #:got "(repos!")))))

(define analysis-suite
  (suite "The analysis and the rulesets a snapshot writes"
         (test
          "the switches and the ruleset are written as a file declares them"
          (let* ((set (capture-ruleset RULESET))
                 (text (declaration-text (declaration "jjba23/gh-styr"
                                                      LIVE
                                                      TOPICS
                                                      #f
                                                      (list set)
                                                      '((codeql? . #t)
                                                        (ai-scan? . #f))))))
            (assert-contains #:expect text
                             #:got "#:codeql? #t")
            (assert-contains #:expect text
                             #:got "#:ai-scan? #f")
            (assert-contains #:expect text
                             #:got "#:rulesets (list")
            (assert-contains #:expect text
                             #:got "(ruleset \"branch-ruleset\"")
            (assert-contains #:expect text
                             #:got "(ruleset-rule 'pull-request")
            (assert-contains #:expect text
                             #:got "(bypass-actor 'repository-role 5")))
         (test "the ruleset and the switches read back with nothing to change"
          (let* ((path (scratch-file "analysis-round-trip.scm"))
                 (set (capture-ruleset RULESET)))
            (call-with-output-file path
              (lambda (port)
                (display (snapshot-text (list (declaration "jjba23/gh-styr"
                                                           LIVE
                                                           TOPICS
                                                           #f
                                                           (list set)
                                                           '((codeql? . #t)
                                                             (ai-scan? . #f)))))
                         port)))
            (let ((repository (car (load-config path))))
              (assert-equal #:expect 1
                            #:got (length (repository-rulesets repository)))
              (assert-equal #:expect '()
                            #:got (ruleset-changes (car (repository-rulesets
                                                         repository))
                                                   (list RULESET)))
              (assert-eq #:expect #t
                         #:got (assoc-ref (repository-scanning repository)
                                          'codeql?))
              (assert-equal #:expect '()
                            #:got (scanning-changes (repository-scanning
                                                     repository) CODEQL-ON
                                                    AI-OFF)))))))

(define fetched-analysis-suite
  (suite "Fetching the analysis and the rulesets"
         (test "the snapshot states what the forge holds"
               (let ((out (scratch-file "analysis.scm")))
                 (assert-equal #:expect 0
                               #:got (snapshot-config out #f))
                 (assert-contains #:expect (read-file out)
                                  #:got "#:codeql? #f")
                 (assert-contains #:expect (read-file out)
                                  #:got "#:rulesets (list")
                 (let ((repository (car (load-config out))))
                   (assert-equal #:expect 1
                                 #:got (length (repository-rulesets repository)))
                   (assert-equal #:expect '()
                                 #:got (ruleset-changes (car (repository-rulesets
                                                              repository))
                                                        (list RULESET))))))))

(define (spec)
  (unless (file-exists? SCRATCH)
    (mkdir SCRATCH))
  (setenv "FAKE_GH_DIR" SCRATCH)
  (gh-program FAKE-GH)
  (veritas-run capture-suite
               text-suite
               round-trip-suite
               symmetry-suite
               fetch-suite
               analysis-suite
               fetched-analysis-suite))
