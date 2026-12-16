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
  "Return the protection JSON of BRANCH, or #f when it is not protected.

The branch endpoint says whether anything is protected before the protection
endpoint is asked: a branch with no protection answers 404 there, and a plan
should read that as every default rather than as a failure."
  (let* ((encoded (url-encode-segment branch))
         (base (format #f "/repos/~a/branches/~a" full-name encoded))
         (info (gh-json "GET" base)))
    (if (eq? (assoc-ref info "protected") #t)
        (gh-json "GET" (string-append base "/protection"))
        #f)))

(define (protected-branches full-name)
  "Return `(NAME . PROTECTION)' pairs for the protected branches of FULL-NAME.

`fetch' writes these as the `branch' forms of a repository, so a snapshot says
what the forge protects rather than what somebody remembers protecting."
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
                             (encoded (url-encode-segment name)))
                        (cons name
                              (gh-json "GET"
                                       (format #f
                                               "/repos/~a/branches/~a/protection"
                                               full-name encoded))))
                      #f))
                entries)))

;;; RULESETS AND ANALYSIS

(define (repository-ruleset-list full-name)
  "Return every ruleset of FULL-NAME, each read in full.

The listing names a ruleset and says it is active; only the ruleset's own
endpoint carries the rules and the conditions a plan compares."
  (map (lambda (summary)
         (gh-json "GET"
                  (format #f "/repos/~a/rulesets/~a" full-name
                          (assoc-ref summary "id"))))
       (json-array (gh-json "GET"
                            (format #f "/repos/~a/rulesets" full-name)))))

(define (code-scanning-setup full-name)
  "Return what the code scanning default setup of FULL-NAME is.

An answer of `not-configured' is returned as the state it says, not raised:
the endpoint refuses only when the repository cannot have code scanning at
all."
  (gh-json "GET"
           (format #f "/repos/~a/code-scanning/default-setup" full-name)))

(define (ai-scan full-name)
  "Return the AI Scan switches of FULL-NAME."
  (gh-json "GET"
           (format #f "/repos/~a/code-scanning/ai-scan" full-name)))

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
