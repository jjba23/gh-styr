;; gh-styr --- test: veritas/unit/github-spec
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (veritas unit github-spec)
  #:use-module (gh-styr github)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (json)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (veritas all))

;;; CONSTANTS

;; A scratch directory of this run's own, so two runs never read each other's
;; requests, and nothing is written into the tree.
(define SCRATCH
  (format #f "/tmp/gh-styr-github-~a-~a"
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

(define (recorded-bodies)
  "Return every body the fake `gh' was handed, parsed as JSON.

The suites run concurrently, so the bodies are read as a set and matched by
what they contain rather than by their order."
  (let ((lines (delete ""
                       (map string-trim-both
                            (string-split (recorded "bodies") #\newline)))))
    (map json-string->scm lines)))

(define (raises? thunk)
  "Return #t when calling THUNK raises, else #f."
  (catch #t
         (lambda ()
           (thunk) #f)
         (lambda args
           #t)))

;;; SUITES

(define argv-suite
  (suite "The words a request is run with"
         (test "a read is gh api, a method and a path"
               (assert-equal #:expect '("gh" "api" "--method" "GET"
                                        "/repos/jjba23/gh-styr")
                             #:got (parameterize ((gh-program "gh"))
                                     (api-argv "GET" "/repos/jjba23/gh-styr"))))
         (test "a write carries its body as a file, never as words"
               (assert-equal #:expect '("gh" "api"
                                        "--method"
                                        "PATCH"
                                        "/repos/jjba23/gh-styr"
                                        "--input"
                                        "/tmp/body.json")
                             #:got (parameterize ((gh-program "gh"))
                                     (api-body-argv "PATCH"
                                                    "/repos/jjba23/gh-styr"
                                                    "/tmp/body.json"))))
         (test "the program is a parameter, so a spec can name its own"
               (assert-equal #:expect '("somewhere/gh" "api" "--method" "GET"
                                        "/repos/jjba23/gh-styr")
                             #:got (parameterize ((gh-program "somewhere/gh"))
                                     (api-argv "GET" "/repos/jjba23/gh-styr"))))))

(define reading-suite
  (suite "What the forge answers"
         (test "the settings of a repository are an alist of what it said"
               (let ((state (repository-state "jjba23/gh-styr")))
                 (assert-equal #:expect
                  "Declarative GitHub repository configuration in GNU Guile Scheme"
                  #:got (assoc-ref state "description"))
                 (assert-eq #:expect #f
                            #:got (assoc-ref state "has_wiki"))
                 (assert-equal #:expect "PR_TITLE"
                               #:got (assoc-ref state
                                                "squash_merge_commit_title"))))
         (test "the topics are a list of strings"
               (assert-equal #:expect '("scheme" "guile")
                             #:got (repository-topics "jjba23/gh-styr")))
         (test "a repository that is not there fails loudly"
               (assert-true (raises? (lambda ()
                                       (repository-state "jjba23/missing")))
                            #:name "gh exits non-zero and the program raises"))))

(define listing-suite
  (suite "The repositories the token can see"
         (test "every page is one array, asked for by --paginate --slurp"
               (let ((repositories (all-repositories)))
                 (assert-equal #:expect 1
                               #:got (length repositories))
                 (assert-equal #:expect "jjba23/gh-styr"
                               #:got (assoc-ref (car repositories) "full_name")))
               (assert-contains #:expect (recorded "calls")
                                #:got
                                "/user/repos?per_page=100&sort=full_name"))))

(define writing-suite
  (suite "What a write sends"
         (test "a patch is one request, with its body in a file"
               (patch-repository! "jjba23/gh-styr"
                                  '(("has_wiki" . #f)
                                    ("description" . "a repository")))
               (assert-contains #:expect (recorded "calls")
                #:got "--method PATCH /repos/jjba23/gh-styr --input")
               (let ((sent (find (lambda (body)
                                   (assoc "has_wiki" body))
                                 (recorded-bodies))))
                 (assert-not-empty #:got sent
                                   #:name "the body reached gh as a file")
                 (assert-eq #:expect #f
                            #:got (assoc-ref sent "has_wiki"))
                 (assert-equal #:expect "a repository"
                               #:got (assoc-ref sent "description"))))
         (test "the topics are a names object"
               (put-topics! "jjba23/gh-styr"
                            '("guile" "scheme"))
               (assert-contains #:expect (recorded "calls")
                                #:got
                                "--method PUT /repos/jjba23/gh-styr/topics"))))

(define branches-suite
  (suite "Branch protection requests"
         (test "a branch name is one URL path segment"
               (assert-equal #:expect "release%2F1.0"
                             #:got (url-encode-segment "release/1.0")))
         (test "a protected branch answers its protection"
               (assert-eq #:expect #t
                          #:got (assoc-ref (assoc-ref (branch-protection
                                                       "jjba23/gh-styr" "trunk")
                                                      "enforce_admins")
                                           "enabled")))
         (test "an unprotected branch has no protection to read"
               (assert-eq #:expect #f
                          #:got (branch-protection "jjba23/gh-styr"
                                                   "unprotected")))
         (test "the protected branches are listed with their protection"
               (let ((branches (protected-branches "jjba23/gh-styr")))
                 (assert-equal #:expect 1
                               #:got (length branches))
                 (assert-equal #:expect "trunk"
                               #:got (car (car branches)))))
         (test "a branch a ruleset covers has no protection of its own"
               ;; The listing says `protected' for a branch a ruleset covers,
               ;; and its protection endpoint answers 404 -- read as every
               ;; default, the way an unprotected branch is.
               (assert-eq #:expect #f
                          #:got (branch-protection "jjba23/gh-styr"
                                                   "ruleset-only")))
         (test "the listing leaves out a branch that only a ruleset protects"
               (assert-equal #:expect '("trunk")
                             #:got (map car (protected-branches
                                             "jjba23/gh-styr"))))
         (test "a protection write names the branch endpoint"
               (put-branch-protection! "jjba23/gh-styr" "release/1.0"
                                       '(("enforce_admins" . #t)))
               (assert-contains #:expect (recorded "calls")
                #:got
                "--method PUT /repos/jjba23/gh-styr/branches/release%2F1.0/protection"))))

(define rulesets-suite
  (suite "Ruleset and analysis requests"
         (test "every ruleset of a repository is read in full"
               (let ((sets (repository-ruleset-list "jjba23/gh-styr")))
                 (assert-equal #:expect 1
                               #:got (length sets))
                 (assert-equal #:expect "branch-ruleset"
                               #:got (assoc-ref (car sets) "name")))
               (assert-contains #:expect (recorded "calls")
                                #:got
                                "/repos/jjba23/gh-styr/rulesets/26277229"))
         (test "a ruleset is replaced by the endpoint that names its id"
               (put-ruleset! "jjba23/gh-styr" 26277229
                             '(("name" . "branch-ruleset")))
               (assert-contains #:expect (recorded "calls")
                #:got
                "--method PUT /repos/jjba23/gh-styr/rulesets/26277229 --input"))
         (test "a ruleset the forge does not hold yet is created"
               (post-ruleset! "jjba23/gh-styr"
                              '(("name" . "branch-ruleset")))
               (assert-contains #:expect (recorded "calls")
                #:got "--method POST /repos/jjba23/gh-styr/rulesets --input"))
         (test "the codeql default setup is read, and its state written"
               (assert-equal #:expect "not-configured"
                             #:got (assoc-ref (code-scanning-setup
                                               "jjba23/gh-styr") "state"))
               (put-code-scanning-setup! "jjba23/gh-styr"
                                         '(("state" . "configured")))
               (assert-contains #:expect (recorded "calls")
                #:got
                "--method PATCH /repos/jjba23/gh-styr/code-scanning/default-setup --input"))
         (test "the AI Scan switches are read, and written"
               (assert-equal #:expect "disabled"
                             #:got (assoc-ref (ai-scan "jjba23/gh-styr")
                                              "pr_scan"))
               (put-ai-scan! "jjba23/gh-styr"
                             '(("pr_scan" . "enabled")))
               (assert-contains #:expect (recorded "calls")
                #:got
                "--method PATCH /repos/jjba23/gh-styr/code-scanning/ai-scan --input"))
         (test "a repository that cannot report the analysis has no answer to give"
               ;; An archived or private repository answers 403 where one that
               ;; has the analysis answers 200: that is a switch that is off,
               ;; not a run that failed.
               (assert-eq #:expect #f
                          #:got (code-scanning-setup "jjba23/archived"))
               (assert-eq #:expect #f
                          #:got (ai-scan "jjba23/archived")))
         (test "a rate limit is not a repository without an answer"
               (assert-true (raises? (lambda ()
                                       (code-scanning-setup
                                        "jjba23/throttled")))))
         (test "a repository that cannot have rulesets holds none"
               ;; A private repository on a free plan answers 403 for its
               ;; rulesets: no rulesets, not a run that failed.
               (assert-equal #:expect '()
                             #:got (repository-ruleset-list
                                    "jjba23/no-rulesets")))))

(define (spec)
  (unless (file-exists? SCRATCH)
    (mkdir SCRATCH))
  (setenv "FAKE_GH_DIR" SCRATCH)
  (gh-program FAKE-GH)
  (veritas-run argv-suite
               reading-suite
               listing-suite
               writing-suite
               branches-suite
               rulesets-suite))
