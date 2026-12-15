;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The development environment: Guile, guile-json (the API answers, and the
;; bodies this program sends), guile-config (the command line), veritas (the
;; specs), dokgen and Texinfo (the API reference `maak docs' writes),
;; watchexec (the hot-reload loop), and guile-g-golf with GTK 4 and
;; gobject-introspection for the window `gh-styr gui' opens.  Every `maak'
;; task enters it through `guix time-machine -C channels.scm', so the Guix
;; revision is the one `channels.scm' pins.
;;
;; The program itself is never installed here: the tasks run `bin/gh-styr'
;; from the checkout, because the checkout under test is the one being
;; developed.  Neither is `gh': the program calls the GitHub CLI the operator
;; has already signed in, which is what keeps the token out of this tree.

(use-modules (gnu packages)
             (gnu packages curl)
             (gnu packages glib)
             (gnu packages gtk)
             (gnu packages guile)
             (gnu packages guile-xyz)
             (gnu packages rust-apps)
             (gnu packages texinfo)
             (guix build-system guile)
             (guix git-download)
             (guix packages)
             ((guix licenses)
              #:prefix license:))

;;; Veritas is the test framework `maak test' runs: specs are discovered under
;;; test/veritas/unit and their suites are named `(veritas unit ...)'.  A test
;;; framework is the one dependency whose version should be stated by the
;;; project that writes the tests, so it is defined here rather than resolved
;;; from a channel.
(define-public guile-veritas
  (package
    (name "guile-veritas")
    (version "1.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jjba23/veritas.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lb80y2dks68a2jlr5xix9m8pyqnzwiqiaynbl05p463xxhzs0v7"))))
    (build-system guile-build-system)
    (arguments
     (list
      #:source-directory "src"))
    (native-inputs (list guile-3.0))
    (propagated-inputs (list guile-fibers guile-json-4))
    (home-page "https://github.com/jjba23/veritas")
    (synopsis "Testing framework for Guile")
    (description
     "Veritas is a testing framework for Guile with an @acronym{EDSL,
embedded domain specific language} to define test suites.  Emphasis is placed
on legible, maintainable tests.  Veritas shuffles tests and runs them
concurrently by default.")
    (license license:expat)))

;;; Named rather than imported where a name would say less than the package
;;; does: `guile-dokgen' comes from the collection `channels.scm' pins.
(packages->manifest (list guile-3.0-latest
                          guile-json-4
                          (specification->package "guile-config")
                          (specification->package "guile-dokgen")
                          (specification->package "texinfo")
                          guile-veritas
                          watchexec
                          guile-g-golf
                          gtk
                          gobject-introspection))
