;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The command line, as a guile-config specification: the program, its
;; version, and the subcommands that each take the keywords this program has.
;;
;; The exit status is the interface a pipeline reads, so `call' exits with what
;; the command answered rather than falling through: `check' answers 1 when a
;; repository drifted, and a script that runs it does not have to parse a line
;; of output to know.
;;
;; A failure is one marked line rather than a backtrace: the exception is
;; caught here, its message printed, and the process answers 1.  `gui' is
;; resolved when it is asked for, because the GTK interface needs the GObject
;; bindings and the other subcommands do not.
;;
;; @example
;; gh-styr plan
;; gh-styr apply --config ~/Hacking/repos.scm
;; gh-styr check
;; gh-styr fetch --output ~/gh-styr.scm
;; gh-styr gui --config ~/Hacking/repos.scm
;; @end example

;;; Code:

(define-module (gh-styr cli)
  #:use-module (config)
  #:use-module (config api)
  #:use-module (config licenses)
  #:use-module (gh-styr commands)
  #:use-module (gh-styr pretty)
  #:use-module (gh-styr version)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:export (call spec))

;;; ARGUMENTS AND FLAGS

(define config-file
  (switch (name 'config)
          (synopsis "The Scheme file that declares the repositories.")
          (example "repos.scm")
          (default "repos.scm")))

(define snapshot-file
  (switch (name 'output)
          (synopsis "The file `fetch' writes the configuration to.")
          (example "gh-styr.scm")
          (default (string-append (or (getenv "HOME") ".") "/gh-styr.scm"))))

(define repo-pattern
  (switch (name 'repo)
          (synopsis "Only the repositories whose full name contains this text.")
          (example "gh-styr")
          ;; The command line has no absent string, so the empty one selects
          ;; every repository.
          (default "")))

(define force?
  (switch (name 'force)
          (test boolean?)
          (synopsis "Write over an existing file.")
          (default #f)))

;;; CLI SPECIFICATION

(define spec
  (configuration (name 'gh-styr)
                 (synopsis "Configure GitHub repositories from a Scheme file.")
                 (description
                  "gh-styr reads a Scheme file that says what each of your GitHub repositories should look like -- its description, its topics, the merge buttons it offers, the features it switches on, the analysis it runs and the rulesets it holds -- compares that with what the forge actually holds, and applies the difference. It also writes that file from every repository the token can see, public and private, and opens the same comparison as a GTK 4 window built from Guile Scheme.")
                 (version gh-styr-version)
                 (license expat)
                 (author "Josep Bigorra")

                 (subcommands (list (configuration (name 'plan)
                                                   (synopsis
                                                    "Print what differs between the file and GitHub, and change nothing.")
                                                   (keywords (list config-file
                                                                   repo-pattern)))

                                    (configuration (name 'apply)
                                                   (synopsis
                                                    "Send every difference the file declares, and report what was sent.")
                                                   (keywords (list config-file
                                                                   repo-pattern)))

                                    (configuration (name 'check)
                                                   (synopsis
                                                    "Print the difference, and exit 1 when a repository drifted.")
                                                   (keywords (list config-file
                                                                   repo-pattern)))

                                    (configuration (name 'fetch)
                                                   (synopsis
                                                    "Write every repository this account can see, public and private, as a configuration file.")
                                                   (keywords (list
                                                              snapshot-file
                                                              force?)))

                                    (configuration (name 'gui)
                                                   (synopsis
                                                    "Open a GTK 4 window over the configuration file: plan, apply and fetch from the interface.")
                                                   (keywords (list
                                                              config-file
                                                              snapshot-file
                                                              repo-pattern)))))))

;;; OPENING THE WINDOW

(define (gui-module)
  "Return the `(gh-styr gui)' interface, or explain what is missing.

The module is resolved here rather than imported at the top of this file so a
run of `plan' does not need the GObject bindings installed."
  (catch #t
    (lambda ()
      (resolve-interface '(gh-styr gui)))
    (lambda (key . args)
      (error "gh-styr: gui needs guile-g-golf and GTK 4; install them, or use plan/apply/check/fetch."))))

(define (run-gui config output pattern)
  "Open the GTK 4 window over CONFIG, writing a snapshot to OUTPUT."
  ((module-ref (gui-module) 'run-gui) config output pattern))

;;; COMMAND OBSERVER

(define (call command spec)
  "Follow COMMAND, a command line, against the interface SPEC describes.

@strong{command} (list):
  The command line, as Guile's `command-line' returns it.

@strong{spec} (Configuration):
  The `(gh-styr cli)' specification of this program's interface.

@strong{Return value}:
  Nothing: the process exits with the status the command answered, which is
  what a pipeline reads."
  (let* ((options (getopt-config-auto command spec))
         (config (option-ref options 'config))
         (pattern (option-ref options 'repo))
         (status (catch #t
                   (lambda ()
                     (match (full-command options)
                       ((_ "plan")
                        (plan-config config pattern))
                       ((_ "apply")
                        (apply-config config pattern))
                       ((_ "check")
                        (check-config config pattern))
                       ((_ "fetch")
                        (snapshot-config (option-ref options 'output)
                                         (option-ref options 'force)))
                       ((_ "gui")
                        (run-gui config
                                 (option-ref options 'output)
                                 pattern))))
                   (lambda (key . args)
                     (if (eq? key 'match-error)
                         (begin
                           (format #t "ERROR: Command not found: ~a~%~%"
                                   command)
                           (emit-help options) 0)
                         (begin
                           (display (failure (exception-text key args)))
                           1))))))
    ;; The exit happens outside the handler, so a command's own `exit' is not
    ;; mistaken for a failure.
    (exit status)))
