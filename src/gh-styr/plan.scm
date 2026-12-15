;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The difference between what a file declares and what the forge holds, and
;; the request that closes it.
;;
;; Everything here is a pure function of three values: the settings declared,
;; the answer `GET /repos/OWNER/NAME' gave, and the topics it did not carry.
;; Nothing is read, nothing is sent, and nothing is logged -- which is what
;; lets `plan' print the same difference that `apply' sends, and lets a spec
;; assert on both without a network.
;;
;; Two comparisons are worth stating because both are easy to get wrong.  A
;; key the answer omits is not a key to skip: it is a key the forge has off,
;; has empty, or has not set, and a file that declares it wants it otherwise.
;; Topics, on the other hand, are a set: GitHub keeps its own order, so both
;; sides are sorted before they are compared and a reordered file is not a
;; change.

;;; Code:

(define-module (gh-styr plan)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  #:use-module (gh-styr settings)
  #:export (change? change-key
                    change-from
                    change-to
                    plan-changes
                    plan-text
                    shown
                    changes->patch-body
                    changes->topics))

;; One setting that differs: what the file asks for, and what is there.
(define-record-type <change>
  (make-change key from to) change?
  (key change-key)
  (from change-from)
  (to change-to))

;;; COMPARING

(define (setting-changes declared live)
  "Return the settings DECLARED asks for that LIVE does not already say.

The table's order decides the order of the answer, so two runs over two
repositories print changes the same way."
  (fold-right (lambda (setting result)
                (let ((pair (assoc (setting-key setting) declared)))
                  (cond
                    ((or (not pair)
                         ;; Topics are read off their own endpoint, so they are
                         ;; compared by `topics-changes' and listed last.
                         (eq? (setting-kind setting)
                              'topics))
                     result)
                    (else (let ((wanted (cdr pair))
                                (held (decode-setting setting live)))
                            (if (equal? wanted held) result
                                (cons (make-change (setting-key setting) held
                                                   wanted) result)))))))
              '() settings))

(define (sorted strings)
  "Return STRINGS sorted, so two orders of one set compare equal."
  (sort (append strings
                '()) string<?))

(define (topics-changes declared live-topics)
  "Return the change DECLARED asks for in the topics LIVE has, or `()'."
  (let ((pair (assoc 'topics declared)))
    (if (not pair)
        '()
        (let ((wanted (cdr pair))
              (held (or live-topics
                        '())))
          (if (equal? (sorted wanted)
                      (sorted held))
              '()
              (list (make-change 'topics held wanted)))))))

(define (plan-changes declared live live-topics)
  "Return every change DECLARED needs, given the forge's LIVE settings.

DECLARED is a configuration's settings as `expand-settings' returned them, LIVE
is the answer `GET /repos/OWNER/NAME' gave, and LIVE-TOPICS is the answer the
topics endpoint gave.  A setting the file does not name is not compared."
  (append (setting-changes declared live)
          (topics-changes declared live-topics)))

;;; THE REQUEST

(define (assoc-set alist key value)
  "Return ALIST with KEY set to VALUE, replacing any pair already there."
  (cons (cons key value)
        (filter (lambda (pair)
                  (not (equal? (car pair) key))) alist)))

(define (body-set body path value)
  "Return the request BODY with VALUE set at PATH, nesting as it goes."
  (if (null? (cdr path))
      (assoc-set body
                 (car path) value)
      (let ((nested (or (assoc-ref body
                                   (car path))
                        '())))
        (assoc-set body
                   (car path)
                   (body-set nested
                             (cdr path) value)))))

(define (changes->patch-body changes)
  "Return the `PATCH' body CHANGES ask for, or `()' when none of them is one.

Topics are not in it: a topic change is a `PUT' on an endpoint of its own, and
`changes->topics' carries it."
  (fold (lambda (change body)
          (if (eq? (change-key change)
                   'topics) body
              (let* ((setting (setting-for (change-key change)))
                     (encoded (encode-setting setting
                                              (change-to change))))
                (body-set body
                          (car encoded)
                          (cdr encoded)))))
        '() changes))

(define (changes->topics changes)
  "Return the topics CHANGES ask for, or `#f' when the topics are not touched."
  (let ((change (find (lambda (change)
                        (eq? (change-key change)
                             'topics)) changes)))
    (and change
         (change-to change))))

;;; WHAT A PERSON READS

(define (shown value)
  "Return VALUE as a plan writes it: strings quoted, lists as they are."
  (cond
    ((eq? value #t)
     "#t")
    ((eq? value #f)
     "#f")
    ((string? value)
     (format #f "\"~a\"" value))
    ((list? value)
     (format #f "(~{~a~^ ~})"
             (map shown value)))
    (else (format #f "~a" value))))

(define (plan-text name changes)
  "Return the difference CHANGES make to NAME, as lines a person reads."
  (if (null? changes)
      (format #f "~a: no drift~%" name)
      (string-append (format #f "~a~%" name)
                     (apply string-append
                            (map (lambda (change)
                                   (format #f "  ~a: ~a -> ~a~%"
                                           (change-key change)
                                           (shown (change-from change))
                                           (shown (change-to change))))
                                 changes)))))
