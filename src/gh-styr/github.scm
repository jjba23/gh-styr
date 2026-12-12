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
                       patch-repository!
                       put-topics!))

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
