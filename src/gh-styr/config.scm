;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The language a configuration file is written in: `defaults', `repository'
;; and `repos!', which is the whole file.
;;
;; The forms are procedures, so the file is Scheme rather than a settings file
;; with an interpreter bolted on: a hundred repositories that share four topics
;; are a `map' over a list, and a rule that repeats itself is written once.  A
;; keyword and its value are collected exactly as written, and the work of
;; saying what a value means belongs to `(gh-styr settings)'.
;;
;; `#:owner' and the keys that travel on endpoints of their own -- `#:branches',
;; `#:rulesets' and the three analysis switches -- are not settings.  A
;; repository is named by the owner and the name GitHub knows it by, and writing
;; the owner on every line is the sort of repetition a defaults form exists to
;; remove -- so it is read once, used to complete a bare name, and never sent.
;; The others are checked by the module that owns them and kept beside the
;; settings rather than among them.

;;; Code:

(define-module (gh-styr config)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 optargs)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  #:use-module (gh-styr branches)
  #:use-module (gh-styr rulesets)
  #:use-module (gh-styr scanning)
  #:use-module (gh-styr settings)
  #:re-export (branch ruleset ruleset-rule bypass-actor code-scanning-tool)
  #:export (repos! defaults
                   repository
                   current-repos
                   load-config
                   filter-repositories
                   repository?
                   repository-name
                   repository-settings
                   repository-branches
                   repository-rulesets
                   repository-scanning))

;; A repository as the program uses it: the full name every request is built
;; from, the settings that were declared for it, the branch protections it
;; declares, the rulesets it holds, and the analysis switches it has on.
(define-record-type <repository>
  (make-repository name settings branches rulesets scanning)
  repository?
  (name repository-name)
  (settings repository-settings)
  (branches repository-branches)
  (rulesets repository-rulesets)
  (scanning repository-scanning))

;; The keys a file writes that are not repository settings: each travels on an
;; endpoint of its own and is checked by the module that owns it.
(define other-keys
  '(owner branches rulesets codeql? ai-scan? ai-repository-scan?))

;; A form as it was written: `defaults' with no name, or `repository' with
;; the name its author gave it.
(define-record-type <declaration>
  (make-declaration kind name options) declaration?
  (kind declaration-kind)
  (name declaration-name)
  (options declaration-options))

;; What the last file declared.  A configuration file is read for its effect,
;; the way a settings file is, and this is the effect it has.
(define *repositories*
  '())

;;; ERRORS

(define (fail template . arguments)
  "Raise an error naming this program, TEMPLATE formatted with ARGUMENTS."
  (error (apply format #f
                (string-append "gh-styr: " template) arguments)))

;;; THE FORMS

(define (options->pairs options)
  "Return the keyword OPTIONS of a form as `(KEY . VALUE)' pairs."
  (let loop
    ((rest options)
     (pairs '()))
    (cond
      ((null? rest)
       (reverse pairs))
      ((keyword? (car rest))
       (when (null? (cdr rest))
         (fail "~s has no value"
               (car rest)))
       (loop (cddr rest)
             (cons (cons (keyword->symbol (car rest))
                         (cadr rest)) pairs)))
      (else (fail "~s is not a keyword: every value is written as #:KEY VALUE"
             (car rest))))))

(define* (defaults #:rest options)
  "Return the settings every repository in the file shares.

Exactly one of these is allowed in a file: two answers to \"what is the
default\" is not a default."
  (make-declaration 'defaults #f
                    (options->pairs options)))

(define* (repository name
                     #:rest options)
  "Return the declaration of NAME, with the settings written after it."
  (unless (and (string? name)
               (not (string-null? name)))
    (fail "a repository needs a name, got ~s" name))
  (make-declaration 'repository name
                    (options->pairs options)))

;;; THE WHOLE FILE

(define (full-name name owner)
  "Return the `OWNER/NAME' NAME asks for, or raise when nothing names an owner."
  (cond
    ((string-contains name "/")
     name)
    ((and (string? owner)
          (not (string-null? owner)))
     (string-append owner "/" name))
    (else (fail "~s names no owner; write #:owner \"login\" once, in defaults"
                name))))

(define (declared-branches options)
  "Return the branch declarations OPTIONS carry, or `()'."
  (let ((pair (assoc 'branches options)))
    (check-branches (if pair
                        (cdr pair)
                        '()))))

(define (declared-rulesets options)
  "Return the ruleset declarations OPTIONS carry, or `()'."
  (let ((pair (assoc 'rulesets options)))
    (check-rulesets (if pair
                        (cdr pair)
                        '()))))

(define (declared-scanning options)
  "Return the analysis switches OPTIONS carry, checked, and only those.

A switch the file does not name is a switch gh-styr never mentions, so it is
left out rather than defaulted."
  (filter-map (lambda (pair)
                (and (scanning-key? (car pair))
                     (cons (car pair)
                           (check-scanning (car pair)
                                           (cdr pair))))) options))

(define (declaration->repository declaration shared)
  "Return the repository DECLARATION declares, over the SHARED defaults."
  (let* ((options (merge-settings shared
                                  (declaration-options declaration)))
         (settings (expand-settings (filter (lambda (pair)
                                              (not (memq (car pair) other-keys)))
                                            options))))
    (make-repository (full-name (declaration-name declaration)
                                (assoc-ref options
                                           'owner)) settings
                     (declared-branches options)
                     (declared-rulesets options)
                     (declared-scanning options))))

(define (repos! . declarations)
  "Keep the repositories DECLARATIONS declare, and return them.

The order is the order the file writes them in, so a plan reads the way the
file does."
  (for-each (lambda (declaration)
              (unless (declaration? declaration)
                (fail "repos! takes defaults and repository forms, got ~s"
                      declaration))) declarations)
  (let* ((shared-forms (filter (lambda (declaration)
                                 (eq? (declaration-kind declaration)
                                      'defaults)) declarations))
         (repository-forms (filter (lambda (declaration)
                                     (eq? (declaration-kind declaration)
                                          'repository)) declarations)))
    (when (> (length shared-forms) 1)
      (fail "two defaults forms; a file shares one set of defaults"))
    (when (null? repository-forms)
      (fail "no repository is declared"))
    (let* ((shared (if (null? shared-forms)
                       '()
                       (declaration-options (car shared-forms))))
           (repositories (map (lambda (form)
                                (declaration->repository form shared))
                              repository-forms)))
      (set! *repositories* repositories) repositories)))

(define (current-repos)
  "Return the repositories the configuration in force declares."
  (when (null? *repositories*)
    (fail "no configuration has been read")) *repositories*)

(define (filter-repositories repositories pattern)
  "Return the repositories of REPOSITORIES whose name contains PATTERN.

An empty PATTERN or `#f' selects every repository.  The match is a
case-insensitive substring of the full `OWNER/NAME' name, so a run can pick
one repository, or one family of them, out of an account."
  (if (or (not pattern)
          (string-null? pattern))
      repositories
      (let ((needle (string-downcase pattern)))
        (filter (lambda (repository)
                  (string-contains (string-downcase (repository-name repository))
                                   needle))
                repositories))))

;;; READING A FILE

(define (load-config path)
  "Read the configuration at PATH, and return the repositories it declares.

The file is Scheme and is loaded as such: it is the operator's own program, the
way a `maak.scm' is, and a value it computes is a value this program uses."
  (unless (file-exists? path)
    (fail "there is no configuration file at ~a" path))
  ;; A file that declares nothing must not inherit the last one's answer.
  (set! *repositories*
        '())
  (primitive-load path)
  (current-repos))
