;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Branch protection: what a `branch' form states about one branch, and the
;; two directions that statement travels.
;;
;; GitHub's endpoint replaces a branch's whole protection in one `PUT', so a
;; `branch' form states the whole protection of that branch: a key that is not
;; written takes its GitHub default, and `plan' shows turning it off as a
;; change rather than hiding it.  The table is the program's whole idea of a
;; protection key, the way `(gh-styr settings)' is for repository settings,
;; and the same table encodes the `PUT' body and decodes what the forge
;; reports.
;;
;; The live answer wraps each switch in an object (`{"enabled": true}`) while
;; the request takes the boolean itself; both spellings are read off the same
;; row so a round trip cannot disagree with itself.

;;; Code:

(define-module (gh-styr branches)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 optargs)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  #:export (branch branch?
                   branch-name
                   branch-options
                   check-branches
                   branch-protection-body
                   branch-live-options
                   capture-branch
                   branch-option-equal?))

;; One protection setting: the key a file writes, where the live answer keeps
;; it, what it takes, and what an unwritten key means.
(define-record-type <branch-option>
  (make-branch-option key field kind default) branch-option?
  (key option-key)
  (field option-field)
  (kind option-kind)
  (default option-default))

;; A branch as the program uses it: its name and every protection setting,
;; with the defaults filled in.
(define-record-type <branch>
  (make-branch name options) branch?
  (name branch-name)
  (options branch-options))

;; Every branch protection key this program manages, in the order a plan
;; lists them.
(define branch-settings
  (list (make-branch-option 'required-checks
                            '("required_status_checks" "contexts")
                            'checks '())
        (make-branch-option 'strict-checks?
                            '("required_status_checks" "strict")
                            'boolean #f)
        (make-branch-option 'required-reviews
                            '("required_pull_request_reviews"
                              "required_approving_review_count")
                            'count 0)
        (make-branch-option 'dismiss-stale-reviews?
                            '("required_pull_request_reviews"
                              "dismiss_stale_reviews")
                            'boolean #f)
        (make-branch-option 'require-code-owner-reviews?
                            '("required_pull_request_reviews"
                              "require_code_owner_reviews")
                            'boolean #f)
        (make-branch-option 'require-last-push-approval?
                            '("required_pull_request_reviews"
                              "require_last_push_approval")
                            'boolean #f)
        (make-branch-option 'enforce-admins?
                            '("enforce_admins" "enabled")
                            'boolean #f)
        (make-branch-option 'required-linear-history?
                            '("required_linear_history" "enabled")
                            'boolean #f)
        (make-branch-option 'allow-force-pushes?
                            '("allow_force_pushes" "enabled")
                            'boolean #f)
        (make-branch-option 'allow-deletions?
                            '("allow_deletions" "enabled")
                            'boolean #f)
        (make-branch-option 'block-creations?
                            '("block_creations" "enabled")
                            'boolean #f)
        (make-branch-option 'required-conversation-resolution?
                            '("required_conversation_resolution" "enabled")
                            'boolean #f)
        (make-branch-option 'lock-branch?
                            '("lock_branch" "enabled")
                            'boolean #f)
        (make-branch-option 'allow-fork-syncing?
                            '("allow_fork_syncing" "enabled")
                            'boolean #f)))

(define maximum-reviews
  6)

;;; ERRORS

(define (fail template . arguments)
  "Raise an error naming this program, TEMPLATE formatted with ARGUMENTS."
  (error (apply format #f
                (string-append "gh-styr: " template) arguments)))

;;; CHECKING A BRANCH

(define forbidden-characters
  "~^:?*[\\")

(define (forbidden-character? character)
  "Return #t when CHARACTER may not appear in a Git branch name."
  (let ((code (char->integer character)))
    (or (<= code 32)
        (= code 127)
        (and (string-contains forbidden-characters (string character)) #t))))

(define (check-branch-name name)
  "Return NAME when it is a branch name, else raise naming it."
  (unless (and (string? name)
               (not (string-null? name))
               (not (string-prefix? "/" name))
               (not (string-suffix? "/" name))
               (not (string-contains name ".."))
               (not (string-suffix? ".lock" name))
               (not (any forbidden-character? (string->list name))))
    (fail "~s is not a branch name" name))
  name)

(define (option-for key)
  "Return the descriptor of KEY, or #f when no branch setting answers to it."
  (find (lambda (option)
          (eq? (option-key option) key)) branch-settings))

(define (options->pairs options)
  "Return the keyword OPTIONS of a `branch' form as `(KEY . VALUE)' pairs."
  (let loop ((rest options)
             (pairs '()))
    (cond
      ((null? rest)
       (reverse pairs))
      ((keyword? (car rest))
       (when (null? (cdr rest))
         (fail "~s has no value" (car rest)))
       (let ((key (keyword->symbol (car rest))))
         (when (assoc key pairs)
           (fail "~s is written twice" key))
         (loop (cddr rest)
               (cons (cons key (cadr rest)) pairs))))
      (else (fail "~s is not a keyword: every value is written as #:KEY VALUE"
                  (car rest))))))

(define (check-option key value)
  "Return VALUE checked against what the branch setting KEY takes."
  (let* ((option (option-for key))
         (kind (and option (option-kind option))))
    (unless option
      (fail "~s is not a branch protection setting" key))
    (case kind
      ((boolean)
       (unless (boolean? value)
         (fail "~s takes #t or #f, got ~s" key value))
       value)
      ((count)
       (unless (and (integer? value)
                    (exact? value)
                    (>= value 0)
                    (<= value maximum-reviews))
         (fail "~s takes a count from 0 to ~a, got ~s" key
               maximum-reviews value))
       value)
      ((checks)
       (unless (and (list? value)
                    (every (lambda (check)
                             (and (string? check)
                                  (not (string-null? check))))
                           value))
         (fail "~s takes a list of non-empty strings, got ~s" key value))
       value)
      (else (fail "~s has no kind this program knows" key)))))

(define (expanded-options declared)
  "Return DECLARED merged over the defaults, in the table's order."
  (map (lambda (option)
         (let ((pair (assoc (option-key option) declared)))
           (cons (option-key option)
                 (if pair (cdr pair) (option-default option)))))
       branch-settings))

(define* (branch name #:rest options)
  "Return the protection declaration of branch NAME with OPTIONS stated.

A key that is not written takes its GitHub default: GitHub's endpoint replaces
a branch's whole protection in one request, so a `branch' form states the
whole protection of that branch."
  (check-branch-name name)
  (let* ((declared (options->pairs options)))
    (for-each (lambda (pair)
                (check-option (car pair) (cdr pair))) declared)
    (let ((expanded (expanded-options declared)))
      (when (and (assoc-ref expanded 'strict-checks?)
                 (null? (assoc-ref expanded 'required-checks)))
        (fail "#:strict-checks? needs #:required-checks"))
      (for-each (lambda (key)
                  (when (and (assoc-ref expanded key)
                             (zero? (assoc-ref expanded 'required-reviews)))
                    (fail "~s needs a positive #:required-reviews" key)))
                '(dismiss-stale-reviews?
                  require-code-owner-reviews?
                  require-last-push-approval?))
      (make-branch name expanded))))

(define (check-branches branches)
  "Return BRANCHES when it is a list of distinct branch declarations, else raise."
  (unless (list? branches)
    (fail "branches takes a list of branch forms, got ~s" branches))
  (for-each (lambda (one)
              (unless (branch? one)
                (fail "branches takes branch forms, got ~s" one))) branches)
  (let loop ((rest branches)
             (seen '()))
    (when (pair? rest)
      (let ((name (branch-name (car rest))))
        (when (member name seen)
          (fail "two branches named ~s; one branch has one protection" name))
        (loop (cdr rest) (cons name seen)))))
  branches)

;;; WHAT THE FORGE REPORTS

(define (path-ref path alist)
  "Return the value ALIST holds at PATH, or #f when it is not there."
  (if (null? path)
      alist
      (let ((pair (and (pair? alist)
                       (assoc (car path) alist))))
        (and pair
             (path-ref (cdr path)
                       (cdr pair))))))

(define (value-list value)
  "Return VALUE, a JSON array, as a list."
  (cond
    ((vector? value)
     (vector->list value))
    ((list? value)
     value)
    (else '())))

(define (decode-option option live)
  "Return OPTION's value in LIVE, the protection answer, or its default."
  (let ((raw (path-ref (option-field option) live)))
    (case (option-kind option)
      ((boolean)
       (eq? raw #t))
      ((count)
       (if (and (integer? raw)
                (>= raw 0))
           raw 0))
      ((checks)
       (filter string? (value-list raw)))
      (else raw))))

(define (branch-live-options live)
  "Return the protection options LIVE reports, in the table's order.

LIVE is the answer `GET .../branches/BRANCH/protection' gave, or `#f' when
the branch is not protected: no protection is every default, which is what a
branch form that writes no key means."
  (map (lambda (option)
         (cons (option-key option)
               (decode-option option live)))
       branch-settings))

(define (capture-branch name live)
  "Return the declaration of branch NAME from the protection LIVE reports."
  (check-branch-name name)
  (make-branch name (branch-live-options live)))

(define (branch-option-equal? key left right)
  "Return #t when two values of the branch setting KEY are the same value.

The required checks are a set: GitHub keeps its own order, so both lists are
sorted before they are compared."
  (if (eq? key 'required-checks)
      (equal? (sort (append left '()) string<?)
              (sort (append right '()) string<?))
      (equal? left right)))

;;; THE REQUEST

(define (branch-protection-body branch)
  "Return the `PUT' body that makes BRANCH's protection what it declares.

`#:strict-checks?' and the review switches live inside objects in the answer
but travel inside objects in the request too, while the plain switches are
booleans at the top level.  An empty checks or reviews object is JSON null,
which is how GitHub turns one off."
  (let ((options (branch-options branch)))
    (list (cons "required_status_checks"
                (let ((checks (assoc-ref options 'required-checks)))
                  (if (null? checks)
                      'null
                      (list (cons "strict"
                                  (assoc-ref options 'strict-checks?))
                            (cons "contexts"
                                  (list->vector checks))))))
          (cons "enforce_admins"
                (assoc-ref options 'enforce-admins?))
          (cons "required_pull_request_reviews"
                (let ((reviews (assoc-ref options 'required-reviews)))
                  (if (zero? reviews)
                      'null
                      (list (cons "dismiss_stale_reviews"
                                  (assoc-ref options
                                             'dismiss-stale-reviews?))
                            (cons "require_code_owner_reviews"
                                  (assoc-ref options
                                             'require-code-owner-reviews?))
                            (cons "required_approving_review_count"
                                  reviews)
                            (cons "require_last_push_approval"
                                  (assoc-ref options
                                             'require-last-push-approval?))))))
          (cons "required_linear_history"
                (assoc-ref options 'required-linear-history?))
          (cons "allow_force_pushes"
                (assoc-ref options 'allow-force-pushes?))
          (cons "allow_deletions"
                (assoc-ref options 'allow-deletions?))
          (cons "block_creations"
                (assoc-ref options 'block-creations?))
          (cons "required_conversation_resolution"
                (assoc-ref options 'required-conversation-resolution?))
          (cons "lock_branch"
                (assoc-ref options 'lock-branch?))
          (cons "allow_fork_syncing"
                (assoc-ref options 'allow-fork-syncing?)))))
