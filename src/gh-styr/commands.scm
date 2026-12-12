;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The three questions the program answers: what differs, change it, and does
;; anything differ.  They are the same two requests and the same comparison in
;; a different order, so they live together and differ only in what they do
;; with the answer.  `fetch' is that reading turned around: it writes the file
;; the other three would compare against.
;;
;; Each returns an exit status rather than exiting, because a status is what
;; the command line has to answer with and a procedure that exits cannot be
;; called twice.  `plan' and `apply' answer 0 when they did what they were
;; asked; `check' answers 1 when a repository drifted, which is what makes it a
;; gate in a pipeline.

;;; Code:

(define-module (gh-styr commands)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (gh-styr config)
  #:use-module (gh-styr github)
  #:use-module (gh-styr plan)
  #:use-module (gh-styr snapshot)
  #:export (plan-config apply-config check-config snapshot-config))

(define (repository-plan repository)
  "Return the changes REPOSITORY needs, from the two questions a plan asks."
  (let ((name (repository-name repository)))
    (plan-changes (repository-settings repository)
                  (repository-state name)
                  (repository-topics name))))

(define (report config)
  "Print the difference every declared repository has, and count the drifting.

One line per repository, so a file of sixty reads as sixty answers, and a
summary line at the end, so a pipeline's log has a number in it."
  (let loop
    ((repositories (load-config config))
     (counted 0)
     (changed 0)
     (drifting 0))
    (if (null? repositories)
        (begin
          (format #t "~a repositories, ~a changes, ~a drifting~%" counted
                  changed drifting) drifting)
        (let* ((repository (car repositories))
               (changes (repository-plan repository)))
          (display (plan-text (repository-name repository) changes))
          (loop (cdr repositories)
                (+ counted 1)
                (+ changed
                   (length changes))
                (if (null? changes) drifting
                    (+ drifting 1)))))))

(define (plan-config config)
  "Print what `apply' would change, and change nothing."
  (report config) 0)

(define (apply-config config)
  "Send every difference the file asks for, and report what was sent.

A repository with nothing to change gets no request at all: the plan is the
whole of what is sent, so a run over sixty repositories in order asks two
questions of each and writes to the ones that drifted."
  (let loop
    ((repositories (load-config config))
     (counted 0)
     (changed 0))
    (if (null? repositories)
        (begin
          (format #t "~a repositories, ~a changed~%" counted changed) 0)
        (let* ((repository (car repositories))
               (name (repository-name repository))
               (changes (repository-plan repository))
               (body (changes->patch-body changes))
               (topics (changes->topics changes)))
          (if (null? changes)
              (format #t "~a: no drift~%" name)
              (begin
                (when (pair? body)
                  (patch-repository! name body))
                (when topics
                  (put-topics! name topics))
                (display (plan-text name changes))))
          (loop (cdr repositories)
                (+ counted 1)
                (if (null? changes) changed
                    (+ changed 1)))))))

(define (check-config config)
  "Print the difference, and answer 1 when any repository drifted."
  (if (zero? (report config)) 0 1))

(define (snapshot-config output force?)
  "Write every repository this account can see to OUTPUT, as a configuration.

The file is one `repository' form per repository, with every setting the forge
reports and the topics of their own endpoint, so loading it and planning over
it finds nothing to change.  An existing OUTPUT is refused unless FORCE? is
true: a first run writes a file a person then edits, and a snapshot that wrote
over it silently would throw those edits away."
  (when (and (not force?)
             (file-exists? output))
    (error (format #f
            "gh-styr: ~a is already there; pass --force to write over it"
            output)))
  (let ((repositories (all-repositories)))
    (when (null? repositories)
      (error "gh-styr: the token sees no repository; nothing was written"))
    (let ((declarations (map (lambda (repository)
                               (let ((name (assoc-ref repository "full_name")))
                                 ;; The listing leaves out the merge settings,
                                 ;; so each repository is asked for the answer
                                 ;; a plan compares against.
                                 (declaration name
                                              (repository-state name)
                                              (repository-topics name))))
                             repositories)))
      (call-with-output-file output
        (lambda (port)
          (display (snapshot-text declarations) port)))
      (format #t "~a repositories written to ~a~%"
              (length declarations) output) 0)))
