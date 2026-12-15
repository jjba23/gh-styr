;; gh-styr --- declarative GitHub repository configuration in GNU Guile Scheme
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The GTK 4 interface, written in Scheme: every widget is a GOOPS object
;; built by g-golf from the Gtk typelib, every callback is a Scheme
;; procedure, and the three actions call the same `repository-plan',
;; `apply-changes!' and `write-snapshot' the command line calls.  There is no
;; UI file and no second implementation of the comparison to drift from it.
;;
;; The window is a sidebar of the declared repositories beside a detail pane
;; that shows one repository's declared description and, once `Plan' has run,
;; its diff: what the forge holds in red, what the file asks for in green.
;; `Apply' sends the drifted repositories, `Fetch' writes a snapshot to the
;; output path, and `Load' reads whatever the configuration entry names.

;;; Code:

(define-module (gh-styr gui)
  #:use-module (ice-9 format)
  #:use-module (ice-9 optargs)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  #:use-module (gh-styr commands)
  #:use-module (gh-styr config)
  #:use-module (gh-styr plan)
  #:use-module (gh-styr pretty)
  #:use-module (oop goops)
  #:use-module (g-golf)
  #:duplicates (merge-generics replace warn-override-core warn last)
  #:export (run-gui))

;; The Gtk classes and methods are imported before this module is expanded, so
;; the bindings `<gtk-...>' and `gtk-...' below resolve at compile time.  The
;; methods carry their long names where a short one would collide with a core
;; binding: `append' and `remove' are Scheme's, `gtk-box-append' is Gtk's.
(eval-when (expand load eval)
  (g-irepository-require "Gtk" #:version "4.0")
  (for-each (lambda (name)
              (gi-import-by-name "Gtk" name))
            '("Application"
              "ApplicationWindow"
              "Button"
              "Box"
              "Entry"
              "HeaderBar"
              "Label"
              "ListBox"
              "ListBoxRow"
              "Orientation"
              "Paned"
              "PolicyType"
              "ScrolledWindow"
              "Separator"
              "Widget"
              "Window")))

;; The window, its widgets, and what the last plan found.  The widget fields
;; are the handles the callbacks need; `repositories' is what the file
;; declared, `changes' an alist of repository name to the changes that
;; repository had (`()' for no drift, absent for not yet planned), and
;; `selected' the repository the detail pane shows.
(define-record-type <ui>
  (make-ui window config-entry output-entry listbox detail status repositories
           changes selected)
  ui?
  (window ui-window)
  (config-entry ui-config-entry)
  (output-entry ui-output-entry)
  (listbox ui-listbox)
  (detail ui-detail)
  (status ui-status)
  (repositories ui-repositories set-ui-repositories!)
  (changes ui-changes set-ui-changes!)
  (selected ui-selected set-ui-selected!))

;;; SMALL WIDGET HELPERS

;; The three colours the default GTK theme does not carry as style classes.
(define colour-success
  "#26a269")

(define colour-warning
  "#e5a50a")

(define colour-error
  "#e01b24")

(define (plural count singular plural)
  "Return COUNT followed by SINGULAR when it is one and PLURAL otherwise."
  (format #f "~a ~a" count
          (if (= count 1) singular plural)))

(define (markup-escape text)
  "Return TEXT escaped for Pango markup.

A description or topic comes from a configuration file or from GitHub, and a
markup label would read a `&' or a `<' in it as structure."
  (string-join (map (lambda (character)
                      (case character
                        ((#\&) "&amp;")
                        ((#\<) "&lt;")
                        ((#\>) "&gt;")
                        ((#\") "&quot;")
                        ((#\') "&apos;")
                        (else (string character))))
                    (string->list text)) ""))

(define (index-of pred items)
  "Return the index of the first item of ITEMS that PRED accepts, or #f."
  (let loop ((rest items)
             (index 0))
    (cond
      ((null? rest)
       #f)
      ((pred (car rest))
       index)
      (else (loop (cdr rest)
                  (+ index 1))))))

(define* (text-label text #:key (classes '()) (wrap? #f) (color #f))
  "Return a left-aligned label holding TEXT, styled with CLASSES and COLOR.

A COLOR is written as Pango markup, because the default theme has no style
class for a coloured label the way it has one for a dim or a title."
  (let ((label (make <gtk-label> #:xalign 0.0 #:hexpand #t)))
    (if color
        (gtk-label-set-markup label
                              (format #f "<span foreground=\"~a\">~a</span>"
                                      color (markup-escape text)))
        (gtk-label-set-label label text))
    (when wrap?
      (gtk-label-set-wrap label #t))
    (for-each (lambda (class)
                (gtk-widget-add-css-class label class)) classes)
    label))

(define (append-children box children)
  "Append every widget of CHILDREN to BOX, one call per child."
  (for-each (lambda (child)
              (gtk-box-append box child)) children))

(define (clear-box box)
  "Remove every child BOX holds."
  (let loop ((child (gtk-widget-get-first-child box)))
    (when child
      (gtk-box-remove box child)
      (loop (gtk-widget-get-first-child box)))))

(define (clear-list listbox)
  "Remove every row LISTBOX holds."
  (let loop ((row (gtk-list-box-get-row-at-index listbox 0)))
    (when row
      (gtk-list-box-remove listbox row)
      (loop (gtk-list-box-get-row-at-index listbox 0)))))

(define (set-status ui text kind)
  "Put TEXT in the status bar, coloured by KIND: `ok', `error' or `info'."
  (let ((label (ui-status ui)))
    (for-each (lambda (class)
                (gtk-widget-remove-css-class label class))
              '("dim-label" "monospace"))
    (let ((color (case kind
                   ((ok) colour-success)
                   ((error) colour-error)
                   (else #f))))
      (if color
          (gtk-label-set-markup label
                                (format #f "<span foreground=\"~a\">~a</span>"
                                        color (markup-escape text)))
          (begin
            (gtk-widget-add-css-class label "dim-label")
            (gtk-label-set-label label text))))))

(define (show-message ui title text)
  "Replace the detail pane with TITLE and a dim line of TEXT."
  (clear-box (ui-detail ui))
  (append-children (ui-detail ui)
                   (list (text-label title #:classes '("title-1"))
                         (text-label text #:classes '("dim-label")
                                     #:wrap? #t))))


;;; THE SIDEBAR

(define (status-of ui name)
  "Return `drift', `clean' or `unplanned' for the repository NAME."
  (let ((changes (assoc-ref (ui-changes ui) name)))
    (cond
      ((not changes)
       'unplanned)
      ((null? changes)
       'clean)
      (else 'drift))))

(define (repository-row ui repository)
  "Return the sidebar row for REPOSITORY."
  (let* ((name (repository-name repository))
         (status (status-of ui name))
         (changes (assoc-ref (ui-changes ui) name))
         (row-box (make <gtk-box> #:orientation 'horizontal #:spacing 8
                        #:margin-top 6 #:margin-bottom 6
                        #:margin-start 8 #:margin-end 8))
         (mark (case status
                 ((drift)
                  (text-label "●" #:color colour-warning))
                 ((clean)
                  (text-label "✓" #:color colour-success))
                 (else (text-label "·" #:classes '("dim-label")))))
         (label (make <gtk-label> #:label name #:xalign 0.0 #:hexpand #t))
         (count (make <gtk-label>
                  #:label (if (and changes (pair? changes))
                              (number->string (length changes))
                              "")
                  #:xalign 1.0)))
    (gtk-widget-add-css-class count "dim-label")
    (append-children row-box (list mark label count))
    (make <gtk-list-box-row> #:child row-box)))

(define (refresh-sidebar ui)
  "Rebuild the sidebar rows from the repositories and the last plan."
  (let ((listbox (ui-listbox ui)))
    (clear-list listbox)
    (for-each (lambda (repository)
                (gtk-list-box-append listbox (repository-row ui repository)))
              (ui-repositories ui))))

(define (select-repository ui name)
  "Show NAME in the detail pane and select its row, or the first row."
  (let* ((repositories (ui-repositories ui))
         (index (or (index-of (lambda (repository)
                                (string=? (repository-name repository) name))
                              repositories) 0)))
    (when (pair? repositories)
      (let ((row (gtk-list-box-get-row-at-index (ui-listbox ui) index)))
        (when row
          (gtk-list-box-select-row (ui-listbox ui) row)))
      (show-repository ui (list-ref repositories index)))))

;;; ONE REPOSITORY IN THE DETAIL PANE

(define (change-block change)
  "Return the widgets showing CHANGE: the key, what was there, what is asked."
  (let ((key (make <gtk-label>
               #:label (symbol->string (change-key change))
               #:xalign 0.0
               #:width-request 200))
        (old (text-label (string-append "- " (shown (change-from change)))
                         #:classes '("monospace")
                         #:color colour-error
                         #:wrap? #t))
        (new (text-label (string-append "+ " (shown (change-to change)))
                         #:classes '("monospace")
                         #:color colour-success
                         #:wrap? #t))
        (values (make <gtk-box> #:orientation 'vertical #:spacing 2
                      #:hexpand #t))
        (row (make <gtk-box> #:orientation 'horizontal #:spacing 12
                              #:hexpand #t)))
    (gtk-widget-add-css-class key "monospace")
    (append-children values (list old new))
    (append-children row (list key values))
    row))

(define (show-repository ui repository)
  "Put REPOSITORY in the detail pane: what is declared, and its diff if any."
  (set-ui-selected! ui (repository-name repository))
  (let* ((name (repository-name repository))
         (settings (repository-settings repository))
         (description (assoc-ref settings 'description))
         (topics (assoc-ref settings 'topics))
         (changes (assoc-ref (ui-changes ui) name))
         (detail (ui-detail ui)))
    (clear-box detail)
    (append-children detail
                     (list (text-label name #:classes '("title-1"))
                           (text-label (or description "(no description)")
                                       #:classes '("dim-label")
                                       #:wrap? #t)
                           (text-label (if (pair? topics)
                                           (string-append "topics: "
                                                          (string-join topics
                                                                       " · "))
                                           "topics: none")
                                       #:classes '("dim-label")
                                       #:wrap? #t)))
    (cond
      ((not changes)
       (append-children detail
                        (list (text-label "Press Plan to compare this repository with GitHub."
                                          #:classes '("dim-label")
                                          #:wrap? #t))))
      ((null? changes)
       (append-children detail
                        (list (text-label "No drift" #:color colour-success))))
      (else
       (append-children detail
                        (list (text-label "Changes" #:classes '("heading"))))
       (for-each (lambda (change)
                   (gtk-box-append detail (change-block change))) changes)))))

;;; THE THREE ACTIONS

(define (load-file ui path)
  "Read PATH into UI, and put its repositories in the sidebar."
  (catch #t
    (lambda ()
      (let ((repositories (load-config path)))
        (set-ui-repositories! ui repositories)
        (set-ui-changes! ui '())
        (gtk-editable-set-text (ui-config-entry ui) path)
        (refresh-sidebar ui)
        (select-repository ui (repository-name (car repositories)))
        (set-status ui (format #f "Loaded ~a from ~a"
                               (plural (length repositories)
                                       "repository" "repositories") path)
                    'ok)))
    (lambda (key . args)
      (set-ui-repositories! ui '())
      (set-ui-changes! ui '())
      (clear-list (ui-listbox ui))
      (show-message ui "No configuration"
                    (exception-text key args))
      (set-status ui (exception-text key args) 'error))))

(define (plan-repositories ui)
  "Ask GitHub about every repository, and place what differs in UI.

The answer is stored as an alist of repository name to changes, so the sidebar
can mark every repository and the detail pane can show one without asking
GitHub again."
  (map (lambda (repository)
         (cons (repository-name repository)
               (repository-plan repository)))
       (ui-repositories ui)))

(define (plan-ui ui)
  "Compare every declared repository with GitHub."
  (if (null? (ui-repositories ui))
      (set-status ui "No configuration loaded" 'error)
      (begin
        (set-status ui "Comparing with GitHub…" 'info)
        (catch #t
          (lambda ()
            (let* ((plans (plan-repositories ui))
                   (total (length plans))
                   (changes (apply + (map (lambda (pair)
                                            (length (cdr pair))) plans)))
                   (drifting (length (filter (lambda (pair)
                                               (pair? (cdr pair))) plans))))
              (set-ui-changes! ui plans)
              (refresh-sidebar ui)
              (let ((first-drift (index-of (lambda (pair)
                                             (pair? (cdr pair))) plans)))
                (select-repository ui
                                   (if first-drift
                                       (car (list-ref plans first-drift))
                                       (car (car plans)))))
              (set-status ui (if (zero? drifting)
                                 (format #f "No drift: all ~a match the file"
                                         (plural total "repository"
                                                 "repositories"))
                                 (format #f "~a · ~a · ~a drifting"
                                         (plural total "repository"
                                                 "repositories")
                                         (plural changes "change" "changes")
                                         drifting))
                          (if (zero? drifting) 'ok 'info))))
          (lambda (key . args)
            (set-status ui (exception-text key args) 'error))))))

(define (apply-ui ui)
  "Plan, then send every difference the file asks for."
  (if (null? (ui-repositories ui))
      (set-status ui "No configuration loaded" 'error)
      (begin
        (set-status ui "Comparing with GitHub…" 'info)
        (catch #t
          (lambda ()
            (let* ((plans (plan-repositories ui))
                   (drifting (filter (lambda (pair)
                                       (pair? (cdr pair))) plans))
                   (sent (apply + (map (lambda (pair)
                                         (length (cdr pair))) drifting))))
              (for-each (lambda (pair)
                          (apply-changes! (car pair) (cdr pair))) drifting)
              ;; A repository that was sent is taken as matching the file; a
              ;; read straight afterwards can still answer from a replica.
              (set-ui-changes! ui
                               (map (lambda (pair)
                                      (cons (car pair)
                                            (if (pair? (cdr pair)) '()
                                                (cdr pair)))) plans))
              (refresh-sidebar ui)
              (select-repository ui (ui-selected ui))
              (set-status ui (if (null? drifting)
                                 "Nothing to apply: every repository matches the file"
                                 (format #f "Applied ~a across ~a"
                                         (plural sent "change" "changes")
                                         (plural (length drifting)
                                                 "repository" "repositories")))
                          'ok)))
          (lambda (key . args)
            (set-status ui (exception-text key args) 'error))))))

(define (fetch-ui ui)
  "Write every repository this account can see to the output entry's path."
  (let ((path (string-trim-both
               (gtk-editable-get-text (ui-output-entry ui)))))
    (if (string-null? path)
        (set-status ui "Name an output file for the snapshot" 'error)
        (begin
          (set-status ui "Reading every repository from GitHub…" 'info)
          (catch #t
            (lambda ()
              (let ((count (write-snapshot path #f)))
                (set-status ui (format #f "Wrote ~a to ~a"
                                       (plural count "repository"
                                               "repositories") path)
                            'ok)))
            (lambda (key . args)
              (set-status ui (exception-text key args) 'error)))))))

;;; THE WINDOW

(define (activate application config-path output-path)
  "Build the interface, connect its callbacks, and show it."
  (let* ((window (make <gtk-application-window>
                   #:application application
                   #:title "gh-styr"
                   #:default-width 1080
                   #:default-height 720))
         (header (make <gtk-header-bar> #:title "gh-styr"))
         (root (make <gtk-box> #:orientation 'vertical))
         (toolbar (make <gtk-box> #:orientation 'horizontal #:spacing 6
                        #:margin-top 8 #:margin-bottom 8
                        #:margin-start 10 #:margin-end 10))
         (config-entry (make <gtk-entry>
                         #:hexpand #t
                         #:placeholder-text "Path to the configuration file"))
         (load-button (make <gtk-button> #:label "_Load" #:use-underline #t))
         (plan-button (make <gtk-button> #:label "_Plan" #:use-underline #t))
         (apply-button (make <gtk-button> #:label "_Apply" #:use-underline #t))
         (paned (make <gtk-paned> #:position 340 #:vexpand #t))
         (listbox (make <gtk-list-box> #:width-request 320))
         (sidebar (make <gtk-scrolled-window> #:child listbox #:vexpand #t
                        #:hscrollbar-policy 'never))
         (detail (make <gtk-box> #:orientation 'vertical #:spacing 10
                       #:margin-top 14 #:margin-bottom 14
                       #:margin-start 16 #:margin-end 16))
         (detail-scroller (make <gtk-scrolled-window>
                            #:child detail #:vexpand #t #:hexpand #t
                            #:hscrollbar-policy 'never))
         (separator (make <gtk-separator> #:orientation 'horizontal))
         (bottom (make <gtk-box> #:orientation 'horizontal #:spacing 6
                       #:margin-top 6 #:margin-bottom 8
                       #:margin-start 10 #:margin-end 10))
         (status (make <gtk-label> #:label "Ready" #:xalign 0.0 #:hexpand #t))
         (output-label (make <gtk-label> #:label "Snapshot" #:xalign 1.0))
         (output-entry (make <gtk-entry> #:width-request 280))
         (fetch-button (make <gtk-button> #:label "_Fetch" #:use-underline #t))
         (ui (make-ui window config-entry output-entry listbox detail status
                      '() '() #f)))
    (gtk-window-set-titlebar window header)
    (gtk-widget-add-css-class plan-button "suggested-action")
    (gtk-widget-add-css-class output-label "dim-label")
    (gtk-editable-set-text config-entry config-path)
    (gtk-editable-set-text output-entry output-path)
    (gtk-window-set-child window root)
    (append-children toolbar (list config-entry load-button plan-button
                                   apply-button))
    (gtk-paned-set-start-child paned sidebar)
    (gtk-paned-set-end-child paned detail-scroller)
    (append-children bottom (list status output-label output-entry
                                  fetch-button))
    (append-children root (list toolbar paned separator bottom))
    (connect load-button 'clicked
             (lambda (button)
               (load-file ui (string-trim-both
                              (gtk-editable-get-text config-entry)))))
    (connect plan-button 'clicked
             (lambda (button)
               (plan-ui ui)))
    (connect apply-button 'clicked
             (lambda (button)
               (apply-ui ui)))
    (connect fetch-button 'clicked
             (lambda (button)
               (fetch-ui ui)))
    (connect listbox 'row-selected
             (lambda (box row)
               (when (and row (pair? (ui-repositories ui)))
                 (let ((index (gtk-list-box-row-get-index row)))
                   (when (< index (length (ui-repositories ui)))
                     (show-repository ui
                                      (list-ref (ui-repositories ui)
                                                index)))))))
    (present window)
    (load-file ui config-path)))

(define (run-gui config output)
  "Open the GTK 4 window over CONFIG, writing a snapshot to OUTPUT.

Returns the status GtkApplication answers with, which is 0 when the window was
closed normally."
  (let ((application (make <gtk-application>
                      #:application-id "org.jjba23.gh-styr")))
    (connect application 'activate
             (lambda (app)
               (activate app config output)))
    (run application '())))
