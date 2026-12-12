;; gh-styr --- a configuration, the way one is written
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; This file describes one repository: gh-styr itself.  `defaults' states what
;; every repository of this account should say, and a `repository' form states
;; what that one adds or overrides.  Run it with
;;
;;   gh-styr plan  --config examples/repos.scm   # what would change
;;   gh-styr apply --config examples/repos.scm   # change it
;;
;; A key that is not written is not managed: `plan' says nothing about it and
;; `apply' leaves it as it is.  That is what lets one defaults form describe a
;; hundred repositories without a setting changed behind anyone's back.

;;; Code:

(use-modules (gh-styr config))

(repos! (defaults #:owner "jjba23"
                  ;; The default branch this account uses everywhere.
                  #:has-issues? #t
                  #:has-discussions? #t
                  #:has-wiki? #f
                  #:has-projects? #f
                  ;; One history, one button: a merge commit is not a way to land a patch here.
                  #:merge-methods '(squash rebase)
                  #:allow-auto-merge? #t
                  #:delete-branch-on-merge? #t
                  #:squash-merge-commit-title 'pr-title
                  ;; The analysis that costs nothing to leave on.
                  #:secret-scanning? #t
                  #:secret-scanning-push-protection? #t)

        (repository "gh-styr"
         #:description
         "Declarative GitHub repository configuration in Lisp (GNU Guile Scheme)"
         #:topics '("guile" "scheme" "lisp" "github" "configuration" "devops")))
