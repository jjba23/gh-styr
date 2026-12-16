;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The vocabulary a configuration file may use: every key this program can
;; manage, the field GitHub keeps it in, and the kind of value it takes.
;;
;; The table is the program's whole idea of what a repository setting is.  A
;; key is here or it is an error; a value is checked against its kind before a
;; request is built; and the two directions a setting travels are read off the
;; same row -- `decode-setting' turns what the forge reports into the value a
;; file would have written, `encode-setting' turns a declared value into the
;; path and the value a request carries.  Reading a setting back is what makes
;; a plan possible at all, so a key that cannot be decoded has no business in
;; the table.
;;
;; Three rows are not one API field.  A security switch lives two levels down,
;; under `security_and_analysis', which is why a field is a path; topics are a
;; list on an endpoint of their own, so they are compared apart from the rest;
;; and `merge-methods' is shorthand for the three merge booleans and never
;; reaches GitHub at all.

;;; Code:

(define-module (gh-styr settings)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  #:export (settings setting?
                     setting-key
                     setting-field
                     setting-kind
                     setting-for
                     managed-key?
                     check-setting
                     expand-settings
                     decode-setting
                     encode-setting
                     merge-settings
                     merge-methods
                     squash-merge-commit-titles
                     merge-commit-messages))

;; One managed setting: the key a file writes, the path GitHub keeps it at,
;; and the kind of value it takes.
(define-record-type <setting>
  (make-setting key field kind) setting?
  (key setting-key)
  (field setting-field)
  (kind setting-kind))

;; The words a squash merge can be titled with, and the GitHub spelling of
;; each.  The file writes the readable one.
(define squash-merge-commit-titles
  '((pr-title . "PR_TITLE") (commit-or-pr-title . "COMMIT_OR_PR_TITLE")
    (pr-title-and-description . "PR_TITLE_AND_DESCRIPTION")))

;; The words a merge commit message can be, and the GitHub spelling of each.
(define merge-commit-messages
  '((pr-title . "PR_TITLE") (pr-body . "PR_BODY")
    (blank . "BLANK")))

;; The buttons a repository can offer, as `#:merge-methods' names them.
(define merge-methods
  '(merge squash rebase))

;; The GitHub ceiling on a repository's topics.
(define maximum-topics
  20)

;; Every setting this program manages, in the order a plan lists them.
(define settings
  (list (make-setting 'description
                      '("description")
                      'string)
        (make-setting 'homepage
                      '("homepage")
                      'string)
        (make-setting 'private?
                      '("private")
                      'boolean)
        (make-setting 'archived?
                      '("archived")
                      'boolean)
        (make-setting 'has-issues?
                      '("has_issues")
                      'boolean)
        (make-setting 'has-wiki?
                      '("has_wiki")
                      'boolean)
        (make-setting 'has-projects?
                      '("has_projects")
                      'boolean)
        (make-setting 'has-discussions?
                      '("has_discussions")
                      'boolean)
        (make-setting 'is-template?
                      '("is_template")
                      'boolean)
        (make-setting 'allow-forking?
                      '("allow_forking")
                      'boolean)
        (make-setting 'web-commit-signoff-required?
                      '("web_commit_signoff_required")
                      'boolean)
        (make-setting 'allow-merge-commit?
                      '("allow_merge_commit")
                      'boolean)
        (make-setting 'allow-squash-merge?
                      '("allow_squash_merge")
                      'boolean)
        (make-setting 'allow-rebase-merge?
                      '("allow_rebase_merge")
                      'boolean)
        (make-setting 'allow-auto-merge?
                      '("allow_auto_merge")
                      'boolean)
        (make-setting 'allow-update-branch?
                      '("allow_update_branch")
                      'boolean)
        (make-setting 'delete-branch-on-merge?
                      '("delete_branch_on_merge")
                      'boolean)
        (make-setting 'squash-merge-commit-title
                      '("squash_merge_commit_title")
                      'squash-title)
        (make-setting 'merge-commit-message
                      '("merge_commit_message")
                      'merge-message)
        (make-setting 'secret-scanning?
                      '("security_and_analysis" "secret_scanning" "status")
                      'status)
        (make-setting 'secret-scanning-push-protection?
                      '("security_and_analysis"
                        "secret_scanning_push_protection" "status")
                      'status)
        ;; Topics live on an endpoint of their own, so they are the last row:
        ;; a plan lists the request that closes them after the rest.
        (make-setting 'topics
                      '("names")
                      'topics)))

;;; ERRORS

(define (fail template . arguments)
  "Raise an error naming this program, TEMPLATE formatted with ARGUMENTS."
  (error (apply format #f
                (string-append "gh-styr: " template) arguments)))

;;; LOOKING A SETTING UP

(define (setting-for key)
  "Return the descriptor of KEY, or #f when no setting answers to it."
  (find (lambda (setting)
          (eq? (setting-key setting) key)) settings))

(define (managed-key? key)
  "Return #t when KEY is a setting this program manages."
  (and (setting-for key) #t))

;;; CHECKING A VALUE

(define (check-topic topic)
  "Return TOPIC when it is a topic GitHub would take, else raise."
  (unless (and (string? topic)
               (string-match "^[a-z0-9][a-z0-9-]{0,49}$" topic))
    (fail "~s is not a topic: lowercase letters, digits and hyphens, up to 50"
     topic)) topic)

(define (check-topics topics)
  "Return TOPICS when it is a list of topics GitHub would take, else raise."
  (unless (and (list? topics)
               (every string? topics))
    (fail "topics takes a list of strings, got ~s" topics))
  (when (> (length topics) maximum-topics)
    (fail "topics takes at most ~a, got ~a" maximum-topics
          (length topics)))
  (map check-topic topics))

(define (check-word mapping key value)
  "Return VALUE when MAPPING has it as a word, else raise naming KEY."
  (unless (assoc value mapping)
    (fail "~s takes ~{~a~^, ~}, got ~s" key
          (map car mapping) value)) value)

(define (check-setting key value)
  "Return VALUE checked against what KEY takes, or raise naming KEY.

A `#f' for a string setting is how a file says \"unset\": GitHub clears the
field rather than keeping the old text."
  (let* ((setting (setting-for key))
         (kind (and setting
                    (setting-kind setting))))
    (unless setting
      (fail "~s is not a setting this program manages" key))
    (case kind
      ((boolean status)
       (unless (boolean? value)
         (fail "~s takes #t or #f, got ~s" key value)) value)
      ((string)
       (unless (or (string? value)
                   (eq? value #f))
         (fail "~s takes a string, or #f to clear it, got ~s" key value))
       ;; `""` and `#f` are the same answer -- "there is nothing here" -- and
       ;; GitHub reports the empty string back for a field cleared with either,
       ;; so both are kept as the one spelling a comparison can recognise.
       (if (and (string? value)
                (string-null? value)) #f value))
      ((squash-title)
       (check-word squash-merge-commit-titles key value))
      ((merge-message)
       (check-word merge-commit-messages key value))
      ((topics)
       (check-topics value))
      (else (fail "~s has no kind this program knows" key)))))

;;; EXPANDING A CONFIGURATION

(define (expand-merge-methods methods)
  "Return the three merge booleans METHODS stands for."
  (unless (and (list? methods)
               (pair? methods))
    (fail "merge-methods takes a list of ~{~a~^, ~}, got ~s" merge-methods
          methods))
  (for-each (lambda (method)
              (unless (memq method merge-methods)
                (fail "~s is not a merge method: ~{~a~^, ~}" method
                      merge-methods))) methods)
  (unless (= (length methods)
             (length (delete-duplicates methods)))
    (fail "merge-methods names a method twice: ~s" methods))
  (list (cons 'allow-merge-commit?
              (and (memq 'merge methods) #t))
        (cons 'allow-squash-merge?
              (and (memq 'squash methods) #t))
        (cons 'allow-rebase-merge?
              (and (memq 'rebase methods) #t))))

(define (expand-settings declared)
  "Return DECLARED checked, expanded, and ordered the way a plan lists it.

`merge-methods' becomes the three booleans it means, and writing it beside one
of them is refused rather than resolved: two answers to one question is the
drift this program exists to end.  A key no setting answers to is an error,
and so is a value its setting does not take -- both before any request."
  (for-each (lambda (pair)
              (unless (or (eq? (car pair)
                               'merge-methods)
                          (managed-key? (car pair)))
                (fail "~s is not a setting this program manages"
                      (car pair)))) declared)
  (let* ((shorthand (assoc 'merge-methods declared))
         (rest (filter (lambda (pair)
                         (not (eq? (car pair)
                                   'merge-methods))) declared))
         (expanded (if shorthand
                       (begin
                         (for-each (lambda (key)
                                     (when (assoc key declared)
                                       (fail
                                        "~s and merge-methods are two answers to one question"
                                        key)))
                                   '(allow-merge-commit? allow-squash-merge?
                                                         allow-rebase-merge?))
                         (append (expand-merge-methods (cdr shorthand)) rest))
                       rest)))
    (fold-right (lambda (setting result)
                  (let ((pair (assoc (setting-key setting) expanded)))
                    (if pair
                        (cons (cons (car pair)
                                    (check-setting (car pair)
                                                   (cdr pair))) result) result)))
                '() settings)))

;;; THE TWO DIRECTIONS A SETTING TRAVELS

(define (path-ref path alist)
  "Return the value ALIST holds at PATH, or #f when it is not there."
  (if (null? path) alist
      (let ((pair (assoc (car path) alist)))
        (and pair
             (path-ref (cdr path)
                       (cdr pair))))))

(define (config-word mapping spelling)
  "Return the word MAPPING gives SPELLING, or SPELLING when it has none.

A spelling this program does not know is reported as it arrived rather than
refused: a plan should show a change, not an error, when the forge has grown a
word this version has not read yet."
  (let ((pair (find (lambda (entry)
                      (equal? (cdr entry) spelling)) mapping)))
    (if pair
        (car pair) spelling)))

(define (decode-setting setting live)
  "Return the value SETTING has in LIVE, as a file would have written it.

LIVE is the answer `GET /repos/OWNER/NAME' gave, and a key it does not carry is
`#f': a field the answer omits is a field that is not set, which is what a
file says when it leaves the key out of a value it declares.  A string the
forge reports as empty reads as `#f' too, because clearing a field is one
answer spelled two ways and a comparison that did not know it would send the
same request forever."
  (let ((raw (path-ref (setting-field setting) live)))
    (case (setting-kind setting)
      ((boolean)
       (eq? raw #t))
      ((status)
       (equal? raw "enabled"))
      ((string)
       (and (string? raw)
            (not (string-null? raw)) raw))
      ((squash-title)
       (config-word squash-merge-commit-titles raw))
      ((merge-message)
       (config-word merge-commit-messages raw))
      (else raw))))

(define (encode-setting setting value)
  "Return `(PATH . VALUE)' -- where GitHub keeps SETTING, and what to write.

A string setting declared as `#f' is written as the empty string, which is how
GitHub clears a field it will not take `null' for."
  (cons (setting-field setting)
        (case (setting-kind setting)
          ((boolean)
           value)
          ((status)
           (if value "enabled" "disabled"))
          ((string)
           (or value ""))
          ((squash-title)
           (or (assoc-ref squash-merge-commit-titles value) value))
          ((merge-message)
           (or (assoc-ref merge-commit-messages value) value))
          (else value))))

;;; DEFAULTS

(define (merge-settings defaults declared)
  "Return DEFAULTS with DECLARED's pairs taking precedence over them."
  (append declared
          (filter (lambda (pair)
                    (not (assoc (car pair) declared))) defaults)))
