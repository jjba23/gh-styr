;; gh-styr --- the version this program prints and a release writes
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The version is written by hand here, once.  `maak version' reads it, and
;; `maak sync-version' writes it into the few files that cannot read it; the
;; package definitions in this tree read it from this file rather than carry a
;; copy.

;;; Code:

(define-module (gh-styr version)
  #:declarative? #t
  #:export (gh-styr-version))

(define gh-styr-version
  "0.7.0")
