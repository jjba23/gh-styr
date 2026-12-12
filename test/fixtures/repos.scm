;; gh-styr --- test fixture: a configuration file
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The configuration `config-spec' loads.  It states a default, and one
;; repository that takes it and one that overrides it, which is the shape every
;; real file has.

;;; Code:

(use-modules (gh-styr config))

(repos! (defaults #:owner "jjba23"
                  #:has-wiki? #f
                  #:has-projects? #f
                  #:merge-methods '(squash rebase))

        (repository "first"
                    #:description "a repository that takes its defaults"
                    #:topics '("guile" "scheme"))

        (repository "second"
                    #:has-wiki? #t
                    #:description "a repository that overrides one"))
