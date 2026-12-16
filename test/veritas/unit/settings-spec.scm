;; gh-styr --- test: veritas/unit/settings-spec
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (veritas unit settings-spec)
  #:use-module (gh-styr settings)
  #:use-module (veritas all))

;;; HELPERS

(define (setting key)
  "Return the descriptor of KEY, or fail loudly when the table has no such key."
  (or (setting-for key)
      (error "the settings table has no such key" key)))

;;; SUITES

(define vocabulary-suite
  (suite "The vocabulary a configuration may use"
         (test "a key the program does not know is refused"
               (assert-true (managed-key? 'has-wiki?)
                            #:name "has-wiki? is a key")
               (assert-false (managed-key? 'nonsense)
                             #:name "nonsense is not a key")
               (assert-error (lambda ()
                               (expand-settings '((nonsense . #t))))
                #:name "an unknown key raises rather than being ignored"))
         (test "a boolean is a boolean"
               (assert-equal #:expect '((has-wiki? . #f))
                             #:got (expand-settings '((has-wiki? . #f))))
               (assert-error (lambda ()
                               (expand-settings '((has-wiki? . "true"))))
                             #:name "the string \"true\" is not #t")
               (assert-error (lambda ()
                               (expand-settings '((has-wiki? . 1))))
                             #:name "1 is not a boolean"))
         (test "a topic GitHub would refuse is refused here"
               (assert-error (lambda ()
                               (expand-settings '((topics "Guile"))))
                             #:name "an uppercase letter")
               (assert-error (lambda ()
                               (expand-settings '((topics "guile scheme"))))
                             #:name "a space")
               (assert-error (lambda ()
                               (expand-settings '((topics . "guile"))))
                             #:name "a bare string is not a list of topics")
               (assert-equal #:expect '((topics "guile" "scheme"))
                             #:got (expand-settings '((topics "guile" "scheme")))
                             #:name
                             "the order a file writes is the order kept"))
         (test "an enum is one of its words"
               (assert-equal #:expect '((squash-merge-commit-title . pr-title))
                             #:got (expand-settings '((squash-merge-commit-title . pr-title))))
               (assert-error (lambda ()
                               (expand-settings '((squash-merge-commit-title . squishy))))
                             #:name "a word outside the vocabulary"))
         (test "a field the table grew is a boolean like the rest"
               (assert-equal #:expect '((allow-forking? . #t))
                             #:got (expand-settings '((allow-forking? . #t))))
               (assert-equal #:expect '((web-commit-signoff-required? . #f))
                             #:got (expand-settings '((web-commit-signoff-required? . #f))))
               (assert-equal #:expect '((is-template? . #t))
                             #:got (expand-settings '((is-template? . #t)))))
         (test "a setting that is not declared is not in the answer"
               (assert-equal #:expect '()
                             #:got (expand-settings '())))))

(define merge-methods-suite
  (suite "The three merge booleans, said as the methods a repository offers"
         (test "squash and rebase, and no merge commit"
               (let ((expanded (expand-settings '((merge-methods squash rebase)))))
                 (assert-equal #:expect '(allow-merge-commit? . #f)
                               #:got (assoc 'allow-merge-commit? expanded))
                 (assert-equal #:expect '(allow-squash-merge? . #t)
                               #:got (assoc 'allow-squash-merge? expanded))
                 (assert-equal #:expect '(allow-rebase-merge? . #t)
                               #:got (assoc 'allow-rebase-merge? expanded))
                 (assert-false (assoc 'merge-methods expanded)
                               #:name "the shorthand itself is not a setting")))
         (test "squash alone"
               (let ((expanded (expand-settings '((merge-methods squash)))))
                 (assert-equal #:expect '(allow-rebase-merge? . #f)
                               #:got (assoc 'allow-rebase-merge? expanded))))
         (test "a word that is not a method is refused"
               (assert-error (lambda ()
                               (expand-settings '((merge-methods sqaush))))
                             #:name "a misspelling"))
                  (test "a method written twice is refused"
                        (assert-error (lambda ()
                                       (expand-settings '((merge-methods squash squash))))
                                      #:name "one method is one answer"))
                  (test "two answers to one question are refused"
                        (assert-error (lambda ()
                                       (expand-settings '((merge-methods squash)
                                                          (allow-squash-merge? . #t))))
                                      #:name "merge-methods beside allow-squash-merge?"))))

(define encode-suite
  (suite "A declared value, written as the request GitHub takes"
         (test "a flat setting is one field"
               (assert-equal #:expect (cons '("description") "a repository")
                             #:got (encode-setting (setting 'description)
                                                   "a repository"))
               (assert-equal #:expect (cons '("has_wiki") #f)
                             #:got (encode-setting (setting 'has-wiki?) #f)))
         (test "a security switch is a path and a status"
               (assert-equal #:expect (cons '("security_and_analysis"
                                              "secret_scanning" "status")
                                            "enabled")
                             #:got (encode-setting (setting 'secret-scanning?)
                                                   #t))
               (assert-equal #:expect (cons '("security_and_analysis"
                                              "secret_scanning_push_protection"
                                              "status") "disabled")
                             #:got (encode-setting (setting 'secret-scanning-push-protection?)
                                                   #f)))
         (test "an enum is its GitHub spelling"
               (assert-equal #:expect (cons '("squash_merge_commit_title")
                                            "COMMIT_OR_PR_TITLE")
                             #:got (encode-setting (setting 'squash-merge-commit-title)
                                                   'commit-or-pr-title)))))

(define decode-suite
  (suite "What the forge says, read as a value a file could have written"
         (test "a string setting is itself"
               (assert-equal #:expect "a repository"
                             #:got (decode-setting (setting 'description)
                                                   '(("description" . "a repository"))))
               (assert-equal #:expect #f
                             #:got (decode-setting (setting 'description)
                                                   '(("description" . #f)))
                             #:name "an unset description reads as #f")
               (assert-equal #:expect #f
                             #:got (decode-setting (setting 'description)
                                                   '())
                             #:name "a key the answer omits reads as #f"))
         (test "a boolean setting is #t or #f"
               (assert-eq #:expect #t
                          #:got (decode-setting (setting 'has-wiki?)
                                                '(("has_wiki" . #t))))
               (assert-eq #:expect #f
                          #:got (decode-setting (setting 'has-wiki?)
                                                '())))
         (test "a security switch reads its status"
               (assert-eq #:expect #t
                          #:got (decode-setting (setting 'secret-scanning?)
                                                '(("security_and_analysis" ("secret_scanning"
                                                                            ("status" . "enabled"))))))
               (assert-eq #:expect #f
                          #:got (decode-setting (setting 'secret-scanning?)
                                                '(("security_and_analysis" ("secret_scanning"
                                                                            ("status" . "disabled"))))))
               (assert-eq #:expect #f
                          #:got (decode-setting (setting 'secret-scanning-push-protection?)
                                                '())
                          #:name "a forge that reports nothing has it off"))
         (test "a field the table grew reads as a boolean"
               (assert-eq #:expect #t
                          #:got (decode-setting (setting 'allow-forking?)
                                                '(("allow_forking" . #t))))
               (assert-eq #:expect #f
                          #:got (decode-setting (setting 'web-commit-signoff-required?)
                                                '())))
         (test "a cleared field reads as #f however the forge spells it"
               (assert-eq #:expect #f
                          #:got (decode-setting (setting 'description)
                                                '(("description" . ""))))
               (assert-eq #:expect #f
                          #:got (decode-setting (setting 'homepage)
                                                '())
                          #:name "a key the answer omits")
               (assert-equal #:expect '((description . #f))
                             #:got (expand-settings '((description . "")))
                             #:name
                             "and a file that writes \"\" means what #f means"))
         (test "an enum reads back as its own word"
               (assert-equal #:expect 'pr-title
                             #:got (decode-setting (setting 'squash-merge-commit-title)
                                                   '(("squash_merge_commit_title" . "PR_TITLE"))))
               (assert-equal #:expect 'blank
                             #:got (decode-setting (setting 'merge-commit-message)
                                                   '(("merge_commit_message" . "BLANK"))))
               (assert-equal #:expect "SOMETHING_NEW"
                #:got (decode-setting (setting 'squash-merge-commit-title)
                                      '(("squash_merge_commit_title" . "SOMETHING_NEW")))
                #:name
                "a spelling this program does not know is reported as it arrived, so a plan shows a change rather than an error"))))

(define merge-suite
  (suite "What a repository shares, and what it says itself"
         (test "a repository overrides a default"
               (let ((merged (merge-settings '((has-wiki? . #f)
                                               (has-issues? . #t))
                                             '((has-issues? . #f)))))
                 (assert-eq #:expect #f
                  #:got (assoc-ref merged
                                   'has-wiki?)
                  #:name "a default the repository says nothing about stays")
                 (assert-eq #:expect #f
                            #:got (assoc-ref merged
                                             'has-issues?)
                            #:name "a key the repository names wins")))
         (test "a key only the repository names is kept"
               (let ((merged (merge-settings '((has-wiki? . #f))
                                             '((description . "x")))))
                 (assert-equal #:expect "x"
                               #:got (assoc-ref merged
                                                'description))))))

(define (spec)
  (veritas-run vocabulary-suite merge-methods-suite encode-suite decode-suite
               merge-suite))
