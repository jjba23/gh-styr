;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The edge of the program: one request out, one answer back.
;;
;; Requests go through `gh api' rather than through an HTTP client of this
;; program's own, and that is the whole of the authentication story: `gh'
;; already holds the token, honours `GH_HOST' and `GITHUB_TOKEN', and answers
;; for an enterprise host the same way it answers for github.com.  No secret is
;; read here, so no secret can leak from here.
;;
;; A body travels as a file.  `api-body-argv' hands `gh' an `--input' path
;; rather than words, so a description with a quote in it, or a topic with a
;; space that validation should have refused, is never a shell's problem: the
;; argv is a list, `open-pipe*' starts the program directly, and the JSON was
;; written by `(json)' rather than assembled.
;;
;; `gh-program' is a parameter so a spec can point it at a stand-in, which is
;; what keeps the suite offline.

;;; Code:

(define-module (gh-styr github)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:use-module (json)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (gh-program api-argv
                       api-body-argv
                       api-pages-argv
                       gh-json
                       gh-send!
                       all-repositories
                       repository-state
                       repository-topics
                       protected-branches
                       branch-protection
                       repository-ruleset-list
                       code-scanning-setup
                       ai-scan
                       patch-repository!
                       put-topics!
                       put-branch-protection!
                       put-ruleset!
                       post-ruleset!
                       put-code-scanning-setup!
                       put-ai-scan!
                       url-encode-segment))

;; The program a request is made with.  It is the GitHub CLI the operator has
;; signed in, unless a spec says otherwise.
(define gh-program
  (make-parameter "gh"))

;;; THE WORDS A REQUEST IS RUN WITH

(define (api-argv method path)
  "Return the argv a METHOD request of PATH is run with."
  (list (gh-program) "api" "--method" method path))

(define (api-body-argv method path file)
  "Return the argv a METHOD request of PATH is run with, its body in FILE."
  (list (gh-program)
        "api"
        "--method"
        method
        path
        "--input"
        file))

(define (api-pages-argv path)
  "Return the argv a read of every page of PATH is run with, as one array.

`--paginate' asks for the pages and `--slurp' makes them one JSON array rather
than a run of arrays glued together, which is the only form a reader can parse."
  (list (gh-program) "api" "--paginate" "--slurp" path))

;;; RUNNING ONE

(define (run-request argv method path)
  "Run ARGV, and return what it wrote to standard output.

The request is named by METHOD and PATH rather than by its words, because a
failure that lists seven shell words is a failure a reader has to decode.  The
answer `gh' wrote to standard error is left where it is: it is the sentence the
service actually said."
  (let* ((port (apply open-pipe* OPEN_READ argv))
         (text (get-string-all port))
         (status (close-pipe port))
         (exit (status:exit-val status)))
    (unless (and exit
                 (zero? exit))
      (error (format #f "gh-styr: ~a ~a failed (gh exited ~a)" method path
                     (or exit status)))) text))

(define (parse-json text)
  "Return TEXT parsed as JSON, or `()' when it holds nothing."
  (if (string-null? (string-trim-both text))
      '()
      (json-string->scm text)))

(define (gh-json method path)
  "Return what a METHOD request of PATH answered, parsed as JSON."
  (parse-json (run-request (api-argv method path) method path)))

;;; A BODY, IN A FILE

(define (scratch-directory)
  "Return the directory a request body is written to."
  (or (getenv "TMPDIR") "/tmp"))

(define (body-file body)
  "Return the path of a fresh file holding BODY as JSON, written and closed.

`mkstemp!' wants its template to end in the six X's, so the file carries no
extension: what it holds is known by the `--input' that names it."
  (let* ((template (format #f "~a/gh-styr-body-XXXXXX"
                           (scratch-directory)))
         (port (mkstemp! template))
         (name (port-filename port)))
    (scm->json body port)
    (close-port port) name))

(define (gh-send! method path body)
  "Send BODY as the JSON a METHOD request of PATH carries, and return the answer.

The file the body was written to is removed whatever happens, so a run that
fails halfway leaves no request behind."
  (let ((name (body-file body)))
    (dynamic-wind (lambda ()
                    #t)
                  (lambda ()
                    (parse-json (run-request (api-body-argv method path name)
                                             method path)))
                  (lambda ()
                    (when (file-exists? name)
                      (delete-file name))))))

;;; THE TWO QUESTIONS A PLAN ASKS

(define (repository-state full-name)
  "Return the settings GitHub reports for FULL-NAME, as an alist."
  (gh-json "GET"
           (format #f "/repos/~a" full-name)))

(define (json-array value)
  "Return VALUE, a JSON array, as a list.

guile-json reads an array as a vector and an object as an alist, which is a
difference worth naming once rather than remembering at every call site."
  (cond
    ((vector? value)
     (vector->list value))
    ((list? value)
     value)
    (else '())))

(define (repository-topics full-name)
  "Return the topics GitHub reports for FULL-NAME, as a list of strings."
  (let ((answer (gh-json "GET"
                         (format #f "/repos/~a/topics" full-name))))
    (json-array (assoc-ref answer "names"))))

(define (page-entries page)
  "Return PAGE, one answer of a paginated read, as a list of its entries."
  (if (vector? page)
      (vector->list page)
      (list page)))

(define (all-repositories)
  "Return every repository the token can see, as the alists GitHub answers with.

`/user/repos' is the endpoint that lists them the way the token sees them:
public, private, owned, in an organisation and borrowed as a collaborator, which
is what makes the file a snapshot of an account rather than of a search.  The
pages come back as an array of arrays, so the entries are one level down."
  (append-map page-entries
              (json-array (parse-json (run-request (api-pages-argv
                                                    "/user/repos?per_page=100&sort=full_name")
                                                   "GET" "/user/repos")))))

;;; THE TWO REQUESTS THAT CLOSE A DIFFERENCE

(define (url-encode-segment segment)
  "Return SEGMENT percent-encoded for use as one URL path segment.

A branch name may carry a slash (`release/1.0') or another character a path
would read as structure, so the branch is encoded before it names an endpoint."
  (let loop ((bytes (bytevector->u8-list (string->utf8 segment)))
             (parts '()))
    (if (null? bytes)
        (apply string-append (reverse parts))
        (let* ((byte (car bytes))
               (unreserved (or (and (>= byte 65)
                                    (<= byte 90))
                               (and (>= byte 97)
                                    (<= byte 122))
                               (and (>= byte 48)
                                    (<= byte 57))
                               (memv byte '(45 46 95 126)))))
          (loop (cdr bytes)
                (cons (if unreserved
                          (string (integer->char byte))
                          (let ((hex (string-upcase (number->string byte 16))))
                            (string-append "%"
                                           (if (= (string-length hex) 1)
                                               (string-append "0" hex)
                                               hex))))
                      parts))))))

(define (branch-protection full-name branch)
  "Return the protection JSON of BRANCH, or #f when it has none of its own.

The branch endpoint says whether anything is protected before the protection
endpoint is asked, and that answer counts a branch a ruleset covers as
protected too -- while the protection endpoint answers 404 for it, because a
ruleset is not a classic protection.  Both read as every default, which is
what a branch form that writes no key means."
  (let* ((encoded (url-encode-segment branch))
         (base (format #f "/repos/~a/branches/~a" full-name encoded))
         (info (gh-json "GET" base)))
    (if (eq? (assoc-ref info "protected") #t)
        (gh-json-or-absent "GET" (string-append base "/protection"))
        #f)))

(define (protected-branches full-name)
  "Return `(NAME . PROTECTION)' pairs for the protected branches of FULL-NAME.

`fetch' writes these as the `branch' forms of a repository, so a snapshot says
what the forge protects rather than what somebody remembers protecting.  A
branch only a ruleset covers has no protection of its own and is left out: a
`branch' form for it would state a classic protection the forge does not
hold."
  (let* ((entries (append-map page-entries
                              (json-array
                               (parse-json
                                (run-request
                                 (api-pages-argv
                                  (format #f
                                          "/repos/~a/branches?per_page=100"
                                          full-name))
                                 "GET" "/branches"))))))
    (filter-map (lambda (entry)
                  (if (eq? (assoc-ref entry "protected") #t)
                      (let* ((name (assoc-ref entry "name"))
                             (encoded (url-encode-segment name))
                             (protection
                              (gh-json-or-absent
                               "GET"
                               (format #f
                                       "/repos/~a/branches/~a/protection"
                                       full-name encoded))))
                        (and protection
                             (cons name protection)))
                      #f))
                entries)))

;;; A READ THAT MAY FIND NO ANSWER

(define (quiet-argv argv)
  "Return the argv that runs ARGV with its standard error discarded.

A read that may find no answer would otherwise print GitHub's refusal for every
archived repository of an account, which is the refusal the plan already
carries.  The words of ARGV travel as positional parameters: nothing in the
script is assembled from them."
  (append (list "sh" "-c" "exec \"$@\" 2>/dev/null" "sh") argv))

(define (api-include-argv method path)
  "Return the argv a METHOD request of PATH is run with, its status included.

`--include' puts the HTTP status line and the headers in front of the body,
which is how a read tells a repository that cannot answer from a run that
failed."
  (quiet-argv (list (gh-program) "api" "--include" "--method" method path)))

(define (response-split text)
  "Return `(HEADERS . BODY)' from an `--include' answer TEXT."
  (let* ((crlf (string-contains text "\r\n\r\n"))
         (lf (string-contains text "\n\n"))
         (at (cond
               ((and crlf
                     (or (not lf)
                         (< crlf lf)))
                (cons crlf 4))
               (lf (cons lf 2))
               (else #f))))
    (if at
        (cons (substring text 0 (car at))
              (substring text (+ (car at) (cdr at))))
        (cons text ""))))

(define (response-status headers)
  "Return the HTTP status the first line of HEADERS names, or #f."
  (let* ((line (car (string-split headers #\newline)))
         (words (string-split line #\space)))
    (and (>= (length words) 2)
         (string->number (cadr words)))))

(define (rate-limited? headers)
  "Return #t when HEADERS report that no request is left this hour."
  (and (string-contains (string-downcase headers)
                        "x-ratelimit-remaining: 0")
       #t))

(define (gh-json-or-absent method path)
  "Return what a METHOD request of PATH answered, or #f when it has no answer.

A repository that cannot have what is asked about -- archived, private without
the product, or one the token does not administer -- answers 403 or 404 where a
repository that has it answers 200, so both are read as \"not reported\" the
way an unprotected branch reads as every default.  A rate limit answers 403
too, and raises: that is the run that failed, not the repository that has no
answer."
  (let* ((port (apply open-pipe* OPEN_READ
                      (api-include-argv method path)))
         (answer (get-string-all port))
         (parts (response-split answer))
         (status (response-status (car parts))))
    (close-pipe port)
    (cond
      ((eqv? status 200)
       (parse-json (cdr parts)))
      ((and (memv status '(403 404))
            (not (rate-limited? (car parts))))
       #f)
      (else (error (format #f "gh-styr: ~a ~a failed (HTTP ~a)" method path
                           (or status "?")))))))

;;; RULESETS AND ANALYSIS

(define (repository-ruleset-list full-name)
  "Return every ruleset of FULL-NAME, each read in full.

The listing names a ruleset and says it is active; only the ruleset's own
endpoint carries the rules and the conditions a plan compares.  A repository
that cannot have rulesets -- a private one on a plan that does not offer them
-- answers 403 there and holds none."
  (let ((summaries (gh-json-or-absent
                    "GET"
                    (format #f "/repos/~a/rulesets" full-name))))
    (filter-map (lambda (summary)
                  (gh-json-or-absent
                   "GET"
                   (format #f "/repos/~a/rulesets/~a" full-name
                            (assoc-ref summary "id"))))
                (json-array summaries))))

(define (code-scanning-setup full-name)
  "Return what the code scanning default setup of FULL-NAME is, or #f.

An answer of `not-configured' is the state it says; `#f' is a repository that
cannot report one at all, which is a repository whose switch is off."
  (gh-json-or-absent "GET"
                     (format #f "/repos/~a/code-scanning/default-setup"
                              full-name)))

(define (ai-scan full-name)
  "Return the AI Scan switches of FULL-NAME, or #f when it reports none."
  (gh-json-or-absent "GET"
                     (format #f "/repos/~a/code-scanning/ai-scan"
                              full-name)))

(define (put-code-scanning-setup! full-name body)
  "Set the code scanning default setup of FULL-NAME to BODY."
  (gh-send! "PATCH"
            (format #f "/repos/~a/code-scanning/default-setup" full-name) body))

(define (put-ai-scan! full-name body)
  "Set the AI Scan switches of FULL-NAME to BODY."
  (gh-send! "PATCH"
            (format #f "/repos/~a/code-scanning/ai-scan" full-name) body))

(define (put-ruleset! full-name id body)
  "Replace the ruleset ID of FULL-NAME with the request BODY."
  (gh-send! "PUT"
            (format #f "/repos/~a/rulesets/~a" full-name id) body))

(define (post-ruleset! full-name body)
  "Create a ruleset on FULL-NAME from the request BODY."
  (gh-send! "POST"
            (format #f "/repos/~a/rulesets" full-name) body))

(define (patch-repository! full-name body)
  "Set the settings BODY carries on FULL-NAME."
  (gh-send! "PATCH"
            (format #f "/repos/~a" full-name) body))

(define (put-topics! full-name topics)
  "Replace the topics of FULL-NAME with TOPICS.

`names' is an array in the request, so the list becomes a vector: a pair whose
cdr is a list would be read as an object entry with several values."
  (gh-send! "PUT"
            (format #f "/repos/~a/topics" full-name)
            (list (cons "names"
                        (list->vector topics)))))

(define (put-branch-protection! full-name branch body)
  "Replace the protection of BRANCH on FULL-NAME with the request BODY."
  (gh-send! "PUT"
            (format #f "/repos/~a/branches/~a/protection" full-name
                     (url-encode-segment branch)) body))
