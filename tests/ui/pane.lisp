;;;; Tests of the panes, presentations and dialogs on the S-expression
;;;; backend.  tools/test-ui.sh compares the output with pane.expected.

(defpackage "PANE-TEST" (:use "CL" "UI"))
(in-package "PANE-TEST")

(setf *backend* (make-instance 'sexp-backend))

(defun show (title root)
  (format t "~&~%== ~A~%~S~%" title (to-sexp root)))

(defun show-log (title)
  (format t "~&-- ~A~%~{   ~S~%~}" title (backend-log *backend*)))

(defun overlay () (overlay-container *backend*))

;;; ---- an interface: panes, layouts, callbacks, COMPUTED

(define-interface greeter ()
  ((count :initform 0 :accessor greeter-count))
  (:panes
   (name-input text-input-pane :placeholder "Your name" :accessor greeter-name-input
               :callback (lambda (data interface)
                           (format t "enter: ~S ~S~%" data (type-of interface))))
   (greet push-button :text "Greet" :accessor greeter-button
          :callback (lambda (data interface)
                      (format t "callback: ~S~%" data)
                      (incf (greeter-count interface))))
   (message title-pane
            :text (computed (format nil "Hello, ~A! (~D)"
                                    (text-input-pane-text name-input)
                                    (greeter-count interface)))))
  (:layouts
   (main column-layout '(top :separator message "plain text"))
   (top row-layout '(name-input greet) :gap 8))
  (:default-initargs :title "Greeter"))

(let* ((root (make-root))
       (greeter (display (make-instance 'greeter) :container root)))
  (show "interface" root)
  (show-log "displayed")
  (fire (find-node root "input") "input" '(:value "Lisp"))
  (show-log "typed")
  (fire (find-node root "input") "keydown" '(:key "a"))
  (fire (find-node root "input") "keydown" '(:key "Enter"))
  (fire (find-node root "button") "click")
  (show-log "clicked")
  ;; the accessors change the screen
  (setf (button-text (greeter-button greeter)) "Again"
        (pane-enabled (greeter-button greeter)) nil
        (interface-title greeter) "Greeter 2"
        (pane-visible (greeter-name-input greeter)) nil)
  (flush)
  (show-log "setf")
  (format t "find-pane: ~S ~S ~S~%" (pane-name (find-pane greeter 'top))
          (find-pane greeter 'count) (eq (pane-interface (find-pane greeter 'greet)) greeter))
  (quit-interface greeter)
  (show "quit" root))

;;; ---- BINDING: a slot that is another place

(defstate *filter* "")

(let* ((root (make-root))
       (input (make-instance 'text-input-pane :text (binding *filter*) :title "Filter"
                                              :title-position :left :width 200)))
  (contain input :container root)
  (show "binding" root)
  (backend-log *backend*)
  (fire (find-node root "input") "input" '(:value "abc"))
  (format t "*filter* = ~S~%" *filter*)
  (setf *filter* "xyz")
  (flush)
  (show-log "the place was set"))

;;; ---- choices

(defun choice-test (title pane)
  (let ((root (make-root)))
    (contain pane :container root)
    (show title root)
    (backend-log *backend*)
    root))

(let* ((list (make-instance 'list-panel :items '(apple banana cherry)
                                        :print-function #'string-capitalize
                                        :callback-type :data
                                        :selection-callback (lambda (item) (format t "selected ~S~%" item))
                                        :action-callback (lambda (item) (format t "action ~S~%" item))))
       (root (choice-test "list-panel" list)))
  (fire (find-node root "li" :index 1) "click")
  (show-log "banana clicked")
  (fire (find-node root "ul") "keydown" '(:key "ArrowDown"))
  (fire (find-node root "ul") "keydown" '(:key "ArrowDown"))
  (fire (find-node root "ul") "keydown" '(:key "Enter"))
  (fire (find-node root "ul") "keydown" '(:key "Home"))
  (fire (find-node root "li" :index 2) "dblclick")
  (format t "selected-item: ~S~%" (choice-selected-item list))
  (setf (collection-items list) '(banana date))
  (flush)
  (show "other items" root))

(let* ((list (make-instance 'list-panel :items '(1 2 3 4 5) :interaction :multiple-selection
                                        :selected-items '(2)))
       (root (choice-test "multiple selection" list)))
  (fire (find-node root "li" :index 3) "click" '(:shiftkey t))
  (format t "extended: ~S~%" (choice-selected-items list))
  (fire (find-node root "li" :index 2) "click" '(:ctrlkey t))
  (format t "toggled: ~S~%" (choice-selected-items list))
  (fire (find-node root "li" :index 0) "click")
  (format t "clicked: ~S~%" (choice-selected-items list)))

(let* ((option (make-instance 'option-pane :items '(:red :green :blue) :print-function #'string-downcase
                                           :callback-type :item-element
                                           :selection-callback (lambda (item pane)
                                                                 (format t "option ~S ~S~%" item (type-of pane)))))
       (root (choice-test "option-pane" option)))
  (format t "selected-item: ~S~%" (choice-selected-item option))
  (fire (find-node root "select") "change" '(:selectedindex 2))
  (show-log "blue"))

(let* ((radio (make-instance 'radio-button-panel :items '("S" "M" "L") :selected-item "M" :test #'equal))
       (checks (make-instance 'check-button-panel :items '(a b) :orientation :column))
       (root (choice-test "button panels"
                          (make-instance 'column-layout :description (list radio checks)))))
  (fire (find-node root "input" :index 2) "change")
  (fire (find-node root "input" :index 3) "change")
  (fire (find-node root "input" :index 4) "change")
  (fire (find-node root "input" :index 3) "change")
  (format t "radio ~S checks ~S~%" (choice-selected-item radio) (choice-selected-items checks)))

(let* ((table (make-instance 'multi-column-list-panel
                             :items '(("Ada" 36) ("Grace" 85))
                             :columns '((:title "Name" :width 120) (:title "Age" :adjust :right))
                             :column-function #'identity))
       (root (choice-test "multi-column-list-panel" table)))
  (fire (find-node root "tr" :index 2) "click")
  (format t "selected: ~S~%" (choice-selected-item table)))

(let* ((tree (make-instance 'tree-view :roots '(1)
                                       :children-function (lambda (n) (and (< n 4) (list (* 2 n) (1+ (* 2 n)))))
                                       :expandp-function (lambda (n) (= n 1))
                                       :print-function (lambda (n) (format nil "node ~D" n))))
       (root (choice-test "tree-view" tree)))
  (fire (find-node root "span" :class "ui-twisty" :index 0) "click")   ; node 2
  (show-log "node 2 opened")
  (format t "visible: ~S~%" (mapcar #'node-text (find-nodes root "span" :class "ui-item-text")))
  (fire (find-node root "div" :index 1) "click")
  (fire (find-node root "ul") "keydown" '(:key "ArrowDown"))
  (fire (find-node root "ul") "keydown" '(:key "ArrowLeft"))
  (format t "selected ~S, 2 open: ~S~%" (choice-selected-item tree) (tree-view-expanded-p tree 2))
  (format t "visible: ~S~%" (mapcar #'node-text (find-nodes root "span" :class "ui-item-text"))))

;;; ---- other panes

(let* ((check (make-instance 'check-button :text "Bold" :callback-type :data
                                           :callback (lambda (on) (format t "bold: ~S~%" on))))
       (slider (make-instance 'slider :start 0 :end 10 :value 3 :title "Size" :title-position :frame))
       (progress (make-instance 'progress-bar :start 0 :end 10 :value (computed (range-value slider))))
       (text (make-instance 'multi-line-text-input-pane :text "two
lines" :rows 3))
       (output (make-instance 'application-pane
                              :display-function (lambda (pane)
                                                  (declare (ignore pane))
                                                  (html (:p "size " (:b (round (range-value slider))))))))
       (root (make-root)))
  (contain (make-instance 'grid-layout :columns 2
                                       :description (list "Style" check "Size" slider nil progress
                                                          "Text" text "Output" output))
           :container root)
  (show "other panes" root)
  (backend-log *backend*)
  (fire (find-node root "input" :index 0) "change")
  (fire (find-node root "input" :index 1) "input" '(:value "7.5"))
  (show-log "slider moved")
  (format t "value: ~S, text ~S~%" (range-value slider) (text-input-pane-text text)))

;;; ---- layouts: tabs, switching, ratios and dividers

(let* ((a (make-instance 'title-pane :text "A"))
       (b (make-instance 'title-pane :text "B"))
       (tabs (make-instance 'tab-layout :items (list (list "First" a) (list "Second" b))))
       (switch (make-instance 'switchable-layout :description (list "one" (make-instance 'title-pane :text "two"))))
       (row (make-instance 'row-layout :description (list tabs :divider switch) :ratios '(1 nil 2)))
       (root (make-root)))
  (contain row :container root)
  (show "layouts" root)
  (backend-log *backend*)
  (fire (find-node root "button" :index 1) "click")
  (show-log "second tab")
  (setf (switchable-layout-visible-child switch) (second (layout-description switch)))
  (flush)
  (show-log "switched")
  (let ((divider (find-node root "div" :class "ui-divider")))
    (fire divider "pointerdown" '(:clientx 100 :width 240 :height 50))
    (fire divider "pointermove" '(:clientx 130))
    (fire divider "pointerup")
    (fire divider "pointermove" '(:clientx 500)))
  (show-log "divider dragged"))

;;; ---- commands with typed parameters, presentations, ACCEPT

(defmodel person ()
  ((name :initarg :name :accessor person-name)))

(define-presentation-type person () :description "a person")

(defmethod present-object ((person person) type)
  (person-name person))

(defstate *people* nil)
(defstate *log* nil)

(define-command (remove-person :menu "People" :label "Remove…") ((person 'person))
  (setf *people* (remove person *people*)))

(define-command (show-person :label "Show") ((person 'person))
  (push (list :show (person-name person)) *log*))

(define-command (rename-person :menu "People" :label "Rename…" :enabled (and *people* t))
    ((person 'person :prompt "Rename whom?") (name 'string :prompt "New name:"))
  (setf (person-name person) name))

(define-command (add-person :menu "People" :label "Add…" :key "CmdOrCtrl+N") ((name 'string) (age 'integer))
  (push (list :add name age) *log*)
  (setf *people* (append *people* (list (make-instance 'person :name name)))))

(define-command (paint :label "Paint") ((color '(member :red :green)))
  (push (list :paint color) *log*))

(define-presentation-to-command-translator select-person (person show-person) (object)
  (list object))

(defcomponent people ()
  (:div
    (:ul (mapcar (lambda (person)
                   (with-output-as-presentation (person 'person)
                     (:li (person-name person))))
                 *people*))
    (:p "first: " (and *people* (present (first *people*))) " and " (present 42))))

(let* ((root (make-root))
       (ada (make-instance 'person :name "Ada"))
       (bob (make-instance 'person :name "Bob")))
  (setf *people* (list ada bob))
  (mount (people) root)
  (show "presentations" root)
  (format t "parameters: ~S~%" (command-parameters (find-command 'rename-person)))
  ;; a click: the :select translator
  (fire (find-node root "li" :index 1) "click")
  (format t "log: ~S~%" *log*)
  ;; the menu of a presentation
  (fire (find-node root "li" :index 0) "contextmenu" '(:clientx 10 :clienty 20))
  (show "menu of Ada" (overlay))
  (fire (find-node (overlay) "li" :index 1) "click")        ; Remove…
  (format t "people: ~S~%" (mapcar #'person-name *people*))
  (show "after the menu" (overlay))
  ;; a command without its argument asks for it
  (backend-log *backend*)
  (invoke-command 'rename-person)
  (flush)
  (format t "accepting: ~S~%" (accepting-p))
  (show "accepting a person" root)
  (show "the prompt" (overlay))
  (fire (find-node root "span" :index 1) "click")           ; 42 is not a person
  (format t "accepting: ~S~%" (accepting-p))
  (fire (find-node root "li" :index 0) "click")             ; Bob
  (show "then a string" (overlay))
  (show-log "dialog")
  (fire (find-node (overlay) "input") "input" '(:value "Robert"))
  (fire (find-node (overlay) "input") "keydown" '(:key "Enter"))
  (format t "people: ~S, accepting: ~S~%" (mapcar #'person-name *people*) (accepting-p))
  (show "renamed" root)
  (show "no dialog" (overlay))
  ;; Escape cancels
  (invoke-command 'remove-person)
  (flush)
  (fire-global *backend* "keydown" '(:key "Escape"))
  (format t "accepting: ~S, people: ~S~%" (accepting-p) (mapcar #'person-name *people*))
  ;; two dialogs in a row; a number must be one
  (invoke-command 'add-person)
  (flush)
  (fire (find-node (overlay) "input") "input" '(:value "Cy"))
  (fire (find-node (overlay) "button" :index 1) "click")
  (fire (find-node (overlay) "input") "input" '(:value "old"))
  (format t "OK disabled: ~S~%" (getf (second (to-sexp (find-node (overlay) "button" :index 1))) :disabled))
  (fire (find-node (overlay) "input") "keydown" '(:key "Enter"))
  (fire (find-node (overlay) "input") "input" '(:value "41"))
  (fire (find-node (overlay) "button" :index 1) "click")
  (format t "log: ~S~%" *log*)
  ;; MEMBER: a list
  (invoke-command 'paint)
  (flush)
  (show "member" (overlay))
  (fire (find-node (overlay) "li" :index 1) "click")
  (fire (find-node (overlay) "button" :index 1) "click")
  (format t "log: ~S~%" (first *log*))
  ;; cancelled dialogs call nothing
  (invoke-command 'paint)
  (flush)
  (fire (find-node (overlay) "dialog") "cancel")
  (format t "log: ~S, dialogs left: ~D~%" (first *log*) (length (find-nodes (overlay) "dialog"))))

;;; ---- dialogs

(let ((answers '()))
  (flet ((note (&rest values) (push values answers)))
    (display-message "~D files copied" 3)
    (flush)
    (show "message" (overlay))
    (fire (find-node (overlay) "button") "click")
    (prompt-for-confirmation "Delete?" :continuation #'note)
    (flush)
    (fire (find-node (overlay) "button" :index 1) "click")
    (prompt-for-confirmation "Delete?" :continuation #'note)
    (flush)
    (fire (find-node (overlay) "button" :index 0) "click")
    (prompt-for-string "Name:" :text "x" :continuation #'note)
    (flush)
    (abort-dialog)
    (flush)
    (prompt-with-list '(a b c) "Which?" :continuation #'note)
    (flush)
    (fire (find-node (overlay) "li" :index 2) "dblclick")
    (format t "answers: ~S~%" (reverse answers))))

;;; an interface as a dialog

(define-interface login ()
  ()
  (:panes
   (user text-input-pane :title "User")
   (password text-input-pane :title "Password" :password t)
   (ok push-button :text "Log in" :default-p t
       :enabled (computed (plusp (length (text-input-pane-text user))))
       :callback (lambda (data interface)
                   (declare (ignore data interface))
                   (exit-dialog (list (text-input-pane-text user) (text-input-pane-text password))))))
  (:default-initargs :title "Log in"))

(let ((login (make-instance 'login)))
  (display-dialog login :continuation (lambda (value okp) (format t "login: ~S ~S~%" value okp)))
  (flush)
  (show "an interface as a dialog" (overlay))
  (fire (find-node (overlay) "input" :index 0) "input" '(:value "ada"))
  (fire (find-node (overlay) "input" :index 1) "input" '(:value "secret"))
  (fire (find-node (overlay) "button") "click")
  (display-dialog login :continuation (lambda (value okp) (format t "login: ~S ~S~%" value okp)))
  (flush)
  (quit-interface login))

;;; ---- the menu bar and a toolbar

(let ((root (make-root)))
  (setf *people* nil)
  (contain (make-instance 'toolbar :items '(add-person :separator rename-person (paint :red)))
           :menu-bar t :container root)
  (show "menu bar and toolbar" root)
  (fire (find-node root "button" :class "ui-menu-title") "click")
  (show "the menu is open" (find-node root "div" :class "ui-menu-bar"))
  (fire (find-node root "li" :index 2) "click")
  (format t "open menus: ~D, dialogs: ~D~%" (length (find-nodes root "ul"))
          (length (find-nodes (overlay) "dialog")))
  (abort-dialog)
  (fire (find-node root "button" :index 3) "click")
  (format t "log: ~S~%" (first *log*)))

;;; ---- sorting the columns of a table

(let* ((table (make-instance 'multi-column-list-panel
                             :items '(("Grace" 85) ("ada" 36) ("Barbara" 76))
                             :columns '((:title "Name" :sort t) (:title "Age" :sort t :adjust :right)
                                        (:title "Initial"))
                             :column-function (lambda (item) (append item (list (char (first item) 0))))))
       (root (choice-test "sortable columns" table)))
  (flet ((names () (mapcar #'node-text (find-nodes root "td" :class "ui-adjust-left"))))
    (fire (find-node root "th" :index 0) "click")
    (format t "by name: ~S~%" (names))
    (show-log "sorted")
    (fire (find-node root "th" :index 1) "click")
    (format t "by age: ~S~%" (names))
    (fire (find-node root "th" :index 1) "click")
    (format t "descending: ~S ~S~%" (names) (getf (second (to-sexp (find-node root "th" :index 1))) :aria-sort))
    ;; the keys follow what is shown
    (fire (find-node root "div" :class "ui-pane ui-multi-column-list-panel") "keydown" '(:key "Home"))
    (format t "first: ~S~%" (choice-selected-item table))
    (show-log "Home")
    (fire (find-node root "th" :index 1) "click")
    (format t "unsorted: ~S ~S~%" (names) (list-panel-sort-column table))))

;;; ---- drawing

(defstate *radius* 10)

(let* ((clicks '())
       (pane (make-instance 'output-pane
                            :view-width 100 :view-height 50
                            :press-callback (lambda (pane x y)
                                              (declare (ignore pane))
                                              (push (list x y) clicks))
                            :display-callback
                            (lambda (pane)
                              (draw-rectangle pane 0 0 100 50 :radius 4)
                              (with-graphics-state (pane :foreground "red" :thickness 2)
                                (draw-line pane 0 0 100 50)
                                (draw-lines pane '(0 50 50 25 100 50) :dashes '(4 2))
                                (draw-polygon pane '((10 10) (20 10) (15 20)) :filled t :foreground "blue"))
                              (with-output-as-presentation (*people* 'cons)
                                (draw-circle pane 50 25 *radius* :filled t :opacity 1/2))
                              (draw-ellipse pane 50 25 20 10 :fill "yellow")
                              (draw-arc pane 50 25 10 0 (/ pi 2))
                              (draw-path pane "M0 0 L5 5 Z" :class "mark")
                              (with-graphics-translation (pane 10 20)
                                (with-graphics-scale (pane 2)
                                  (draw-string pane "label" 0 0 :anchor :middle :baseline :middle
                                                                :font-size 6)))
                              (with-drawing-group (pane :class "group")
                                (draw-circle pane 1 1 1)
                                (draw-circle pane 2 2 1)))))
       (root (make-root)))
  (contain pane :container root)
  (show "drawing" root)
  (backend-log *backend*)
  (setf *radius* 12.5)
  (flush)
  (show-log "only the circle changes")
  (fire (find-node root "svg") "pointerdown" '(:x 30 :y 40))
  (format t "pressed at ~S~%" clicks)
  (format t "outside a pane: ~A~%" (handler-case (draw-line nil 0 0 1 1) (error (e) e))))

;;; ---- command tables

(define-command (zoom-in :menu "View" :key "CmdOrCtrl+=" :table 'viewer) ()
  (push :zoom *log*))

(define-interface viewer ()
  ()
  (:panes (text title-pane :text "a viewer"))
  (:default-initargs :command-table 'viewer))

(flet ((state ()
         (list (mapcar #'car (command-menus))
               (and (command-for-key (parse-key "Ctrl+=")) t)
               *command-tables*)))
  (let ((root (make-root))
        (viewer (make-instance 'viewer)))
    (format t "~&~%== command tables~%before: ~S~%" (state))
    (display viewer :container root)
    (format t "displayed: ~S~%" (state))
    (quit-interface viewer)
    (format t "quit: ~S~%" (state))))

;;; ---- the command palette

(progn
  (setf *people* (list (make-instance 'person :name "Eve")))
  (invoke-command 'command-palette)
  (flush)
  (flet ((labels-shown () (mapcar #'node-text (find-nodes (overlay) "li"))))
    (format t "~&~%== command palette~%commands: ~S~%" (labels-shown))
    (fire (find-node (overlay) "input") "input" '(:value "re"))
    (format t "matching \"re\": ~S~%" (labels-shown))
    (fire (find-node (overlay) "input") "keydown" '(:key "ArrowDown"))
    (format t "selected: ~S~%" (mapcar #'node-text (find-nodes (overlay) "li" :class "ui-item selected")))
    (fire (find-node (overlay) "input") "keydown" '(:key "Enter"))
    (format t "dialogs: ~D, accepting: ~S~%" (length (find-nodes (overlay) "dialog")) (accepting-p))
    (cancel-accept)
    (abort-dialog)
    (flush)))

;;; ---- an error asks for a restart in a dialog, and the computation goes on

(define-command (save-it :label "Save") ()
  (push (restart-case (error "The disk is full")
          (retry () :report "Try again" :retried)
          (elsewhere () :report "Save elsewhere…" :elsewhere))
        *log*))

(flet ((answer-with (index)
         (setf (backend-waiter *backend*)
               (lambda ()
                 (show "the restarts" (overlay))
                 (fire (find-node (overlay) "button" :index index) "click")))))
  (format t "~&~%== restarts in a dialog~%")
  (backend-log *backend*)
  (answer-with 1)
  (invoke-command 'save-it)
  (flush)
  (format t "chosen: ~S, dialogs left: ~D~%" (first *log*) (length (find-nodes (overlay) "dialog")))
  ;; the last button is ABORT: the command is given up
  (setf (backend-waiter *backend*)
        (lambda () (fire (find-node (overlay) "button" :index 2) "click")))
  (format t "aborted: ~S, log: ~S~%" (invoke-command 'save-it) (first *log*))
  ;; Escape too
  (setf (backend-waiter *backend*) (lambda () (fire (find-node (overlay) "dialog") "cancel")))
  (format t "cancelled: ~S, log: ~S~%" (invoke-command 'save-it) (first *log*))
  (setf (backend-waiter *backend*) nil))

;;; ---- more panes and layouts

(let* ((radios (list (make-instance 'radio-button :text "one" :selected t :group :n)
                     (make-instance 'radio-button :text "two" :group :n)
                     (make-instance 'radio-button :text "other" :group :m)))
       (buttons (make-instance 'push-button-panel :items '(:yes :no) :print-function #'string-capitalize
                                                  :callback-type :data
                                                  :selection-callback (lambda (item) (format t "pressed ~S~%" item))))
       (combo (make-instance 'text-input-choice :items '("red" "green") :text "blue"))
       (root (make-root)))
  (contain (make-instance
            'column-layout
            :description (append radios
                                 (list buttons combo
                                       (make-instance 'password-pane :text "secret")
                                       (make-instance 'editor-pane :text "(defun f ())" :rows 2)
                                       (make-instance 'color-pane :color "#ff0000")
                                       (make-instance 'image-pane :url "logo.png" :description "logo")
                                       (make-instance 'browser-pane :url "https://example.org/" :height 100)
                                       (make-instance 'simple-layout :title "Box" :title-position :frame
                                                                     :description '("inside"))
                                       (make-instance 'pinboard-layout
                                                      :description (list (list (make-instance 'title-pane :text "pinned")
                                                                               10 20 80))))))
           :container root)
  (show "more panes" root)
  (fire (find-node root "input" :index 1) "change")
  (format t "radios: ~S~%" (mapcar #'button-selected radios))
  (fire (find-node root "button" :index 1) "click")
  (fire (find-node root "input" :index 3) "input" '(:value "green"))
  (format t "combo: ~S~%" (text-input-pane-text combo)))

;;; a list with a filter

(let* ((list (make-instance 'list-panel :items '("apple" "banana" "apricot") :filter "Filter"))
       (root (choice-test "a list with a filter" list)))
  (fire (find-node root "input") "input" '(:value "AP"))
  (format t "filtered: ~S~%" (mapcar #'node-text (find-nodes root "li")))
  (fire (find-node root "input") "keydown" '(:key "ArrowDown"))
  (fire (find-node root "input") "keydown" '(:key "ArrowDown"))
  (format t "selected: ~S~%" (choice-selected-item list)))

;;; ---- a graph

(let* ((graph (make-instance 'graph-pane :roots '(a)
                                         :children-function (lambda (node)
                                                              (case node (a '(b c)) (b '(d)) (c '(d))))
                                         :print-function #'string-downcase
                                         :callback-type :data
                                         :action-callback (lambda (item) (format t "action ~S~%" item))))
       (root (choice-test "graph" graph)))
  (fire (find-node root "g" :index 3) "click")
  (format t "selected: ~S, nodes: ~S, edges: ~D~%" (choice-selected-item graph)
          (mapcar #'node-text (find-nodes root "g")) (length (find-nodes root "path")))
  (fire (find-node root "g" :index 0) "dblclick")
  (setf (graph-pane-direction graph) :top-down)
  (flush)
  (format t "top-down: ~S~%" (second (to-sexp (find-node root "rect" :index 1)))))

;;; ---- drag and drop, pointer documentation

(defmodel folder ()
  ((name :initarg :name :accessor folder-name)
   (people :initform nil :accessor folder-people)))

(define-command (file-person :label "File") ((person 'person) (folder 'folder))
  (push (person-name person) (folder-people folder)))

(define-drag-and-drop-translator drop-person (person folder file-person
                                                     :tester (lambda (person folder)
                                                               (not (member (person-name person)
                                                                            (folder-people folder)
                                                                            :test #'equal))))
    (object destination)
  (list object destination))

(let* ((root (make-root))
       (folder (make-instance 'folder :name "Inbox"))
       (eve (make-instance 'person :name "Eve")))
  (contain (make-instance 'application-pane
                          :display-function (lambda (pane)
                                              (declare (ignore pane))
                                              (html (:div (with-output-as-presentation (eve 'person)
                                                            (:b (person-name eve)))
                                                          (with-output-as-presentation (folder 'folder)
                                                            (:i (folder-name folder) " "
                                                                (length (folder-people folder))))))))
           :pointer-documentation t :container root)
  (show "drag and drop" root)
  (fire (find-node root "b") "mouseenter")
  (format t "documentation: ~S~%" (node-text (find-node root "div" :class "ui-pointer-documentation")))
  (fire (find-node root "b") "mouseleave")
  (fire (find-node root "i") "drop")                 ; nothing is dragged
  (fire (find-node root "b") "dragstart")
  (fire (find-node root "i") "dragover")
  (fire (find-node root "i") "drop")
  (format t "filed: ~S ~S~%" (folder-people folder) (node-text (find-node root "i")))
  (fire (find-node root "b") "dragstart")
  (fire (find-node root "i") "drop")                 ; the tester says no
  (format t "filed: ~S~%" (folder-people folder)))

;;; ---- more dialogs

(let ((answers '()))
  (flet ((note (&rest values) (push values answers)))
    (prompt-for-values '(("Name" string :default "Ada") ("Age" integer) ("Admin" boolean)
                         ("Colour" (member :red :green) :default :green))
                       :title "New user" :continuation #'note)
    (flush)
    (show "several values" (overlay))
    (format t "OK disabled: ~S~%" (getf (second (to-sexp (find-node (overlay) "button" :index 1))) :disabled))
    (fire (find-node (overlay) "input" :index 1) "input" '(:value "36"))
    (fire (find-node (overlay) "input" :index 2) "change")
    (fire (find-node (overlay) "button" :index 1) "click")
    (prompt-for-color "Colour:" :color "#00ff00" :continuation #'note)
    (flush)
    (fire (find-node (overlay) "input") "input" '(:value "#0000ff"))
    (fire (find-node (overlay) "button" :index 1) "click")
    (let ((slider (make-instance 'slider :value 5)))
      (popup-confirmer slider "How many?" :value-function #'range-value :ok-check #'plusp
                                          :continuation #'note)
      (flush)
      (fire (find-node (overlay) "input") "input" '(:value 0))
      (format t "OK disabled: ~S~%" (getf (second (to-sexp (find-node (overlay) "button" :index 1))) :disabled))
      (fire (find-node (overlay) "input") "input" '(:value 8))
      (fire (find-node (overlay) "button" :index 1) "click"))
    (setf (backend-file *backend*) '("notes.txt" "hello"))
    (prompt-for-file :accept ".txt" :continuation #'note)
    (set-clipboard "copied")
    (clipboard #'note)
    (format t "answers: ~S~%" (reverse answers))))

;;; a window: a dialog that is not modal

(let ((login (make-instance 'login)))
  (display-dialog login :modal nil :continuation (lambda (value okp) (format t "window: ~S ~S~%" value okp)))
  (flush)
  (backend-log *backend*)
  (display-message "above the window")
  (flush)
  (format t "~&~%== a window~%~S~%" (remove :call (backend-log *backend*) :key #'car :test-not #'eq))
  (format t "dialogs: ~S~%" (mapcar (lambda (node) (getf (second (to-sexp node)) :class))
                                    (find-nodes (overlay) "dialog")))
  ;; EXIT-DIALOG answers the modal one
  (exit-dialog t)
  (fire (find-node (overlay) "button" :class "ui-window-close") "click")
  (format t "dialogs left: ~D~%" (length (find-nodes (overlay) "dialog"))))

;;; ---- everything the table "What of CAPI and CLIM is here" of the README
;;; names is there: classes that can be instantiated and shown, functions
;;; and macros

(let ((classes '(interface title-pane display-pane text-input-pane password-pane
                 multi-line-text-input-pane editor-pane text-input-choice
                 push-button check-button radio-button push-button-panel radio-button-panel
                 check-button-panel list-panel multi-column-list-panel tree-view option-pane
                 graph-pane slider progress-bar toolbar browser-pane output-pane application-pane
                 color-pane image-pane stream-pane interactor-pane
                 column-layout row-layout grid-layout tab-layout switchable-layout simple-layout
                 pinboard-layout docking-layout))
      (functions '(display contain quit-interface find-pane
                   display-dialog exit-dialog abort-dialog popup-confirmer display-message
                   prompt-for-string prompt-for-number prompt-for-confirmation prompt-for-file
                   prompt-for-color prompt-with-list prompt-for-values
                   choice-selected-item choice-selected-items collection-items popup-menu
                   draw-line draw-lines draw-rectangle draw-circle draw-ellipse draw-arc draw-polygon
                   draw-path draw-string draw-image
                   set-clipboard clipboard
                   present present-object presenting accept cancel-accept
                   invoke-command command-palette command-menus render-pane pane-node
                   window-clear write-markup accept-from-string presentation-type-choices
                   interface-window raise-interface tile-windows cascade-windows
                   interface-menus application-menus key-action make-menu-item))
      (macros '(define-interface define-command define-presentation-type with-output-as-presentation
                define-presentation-to-command-translator define-drag-and-drop-translator
                with-graphics-state with-graphics-translation with-graphics-rotation
                with-graphics-scale with-drawing-group computed binding html defcomponent
                with-text-style formatting-table formatting-row formatting-cell formatting-item-list))
      (root (make-root))
      (missing '()))
    (flet ((exported-p (symbol)
             (eq (nth-value 1 (find-symbol (symbol-name symbol) "UI")) :external)))
      ;; every class makes an instance that is put on the display
      (dolist (class classes)
        (handler-case
            (let ((pane (make-instance class)))
              (unless (exported-p class) (push (list :not-exported class) missing))
              (contain pane :container root)
              (quit-interface pane))
          (error (e) (push (list class (princ-to-string e)) missing))))
      (dolist (function functions)
        (unless (and (exported-p function) (fboundp function) (not (macro-function function)))
          (push (list :function function) missing)))
      (dolist (macro macros)
        (unless (and (exported-p macro) (macro-function macro))
          (push (list :macro macro) missing))))
    (backend-log *backend*)
    (format t "~&~%== the names of the README~%~D classes shown, ~D functions, ~D macros; missing: ~S~%"
            (length classes) (length functions) (length macros) missing))

;;; ---- the menus of an interface

(define-command (zoom-out :label "Zoom out") () (push :zoom-out *log*))

(define-interface editor-window ()
  ((wrap :initform nil :accessor editor-wrap)
   (dirty :initform nil :accessor editor-dirty))
  (:panes
   (text multi-line-text-input-pane :text "hello" :pane-menu 'edit-menu)
   (status title-pane :text (computed (format nil "wrap ~S" (editor-wrap interface)))
           :pane-menu (lambda (pane) (declare (ignore pane)) '(zoom-out))))
  (:menus
   (file-menu "&File"
              (("&Save" :key "CmdOrCtrl+S" :enabled (computed (editor-dirty interface))
                        :callback (lambda (data interface)
                                    (push (list :save data) *log*)
                                    (setf (editor-dirty interface) nil)))
               export-menu
               :separator
               zoom-out))
   (export-menu "&Export" (("as &Text" :data :text :callback-type :data
                                       :callback (lambda (data) (push (list :export data) *log*)))
                           (paint :red)))
   (edit-menu "&Edit" (("&Wrap lines" :checked (binding (editor-wrap interface)) :key "Alt+W"
                                      :callback (lambda (data interface)
                                                  (declare (ignore interface))
                                                  (push (list :wrap data) *log*))))))
  (:menu-bar file-menu edit-menu :commands)
  (:default-initargs :title "Editor"))

(let* ((root (make-root))
       (editor (display (make-instance 'editor-window) :container root)))
  (flet ((titles () (mapcar #'node-text (find-nodes root "button" :class "ui-menu-title")))
         (items () (mapcar (lambda (node) (list (node-text node) (getf (second (to-sexp node)) :class)))
                           (find-nodes root "li")))
         (key (string) (let ((action (key-action (parse-key string)))) (and action (progn (funcall action) t)))))
    (format t "~&~%== the menus of an interface~%menu bar: ~S~%" (titles))
    (fire (find-node root "button" :class "ui-menu-title") "click")
    (show "the File menu" (find-node root "div" :class "ui-menu-bar-item"))
    ;; Save is disabled
    (fire (find-node root "li" :index 0) "click")
    (setf (editor-dirty editor) t)
    (flush)
    (fire (find-node root "li" :index 0) "click")
    (format t "log: ~S, open menus: ~D~%" (first *log*) (length (find-nodes root "ul")))
    ;; a menu in a menu, an item with arguments, a command
    (fire (find-node root "button" :class "ui-menu-title") "click")
    (fire (find-node root "li" :index 2) "click")
    (format t "log: ~S~%" (first *log*))
    ;; a check mark is a slot of the interface
    (fire (find-node root "button" :class "ui-menu-title" :index 1) "click")
    (format t "Edit: ~S~%" (items))
    (fire (find-node root "li") "click")
    (format t "log: ~S, wrap: ~S, status: ~S~%" (first *log*) (editor-wrap editor)
            (node-text (find-node root "span" :class "ui-pane ui-title-pane")))
    (fire (find-node root "button" :class "ui-menu-title" :index 1) "click")
    (format t "Edit: ~S~%" (items))
    (fire (find-node root "button" :class "ui-menu-title" :index 1) "click")
    ;; keys: of entries, mnemonics
    (setf (editor-dirty editor) t)
    (format t "keys: ~S ~S ~S" (key "Ctrl+S") (key "Ctrl+S") (key "Alt+W"))
    (format t ", log: ~S, wrap: ~S~%" (subseq *log* 0 2) (editor-wrap editor))
    (key "Alt+F")
    (flush)
    (format t "Alt+F opens: ~S~%" (mapcar #'first (items)))
    (setf (editor-dirty editor) t)
    (key "s")
    (flush)
    (format t "then S: ~S, open menus: ~D~%" (first *log*) (length (find-nodes root "ul")))
    ;; the menus of panes
    (fire (find-node root "textarea") "contextmenu" '(:clientx 5 :clienty 6))
    (format t "menu of the text: ~S~%" (mapcar #'node-text (find-nodes (overlay) "li")))
    (fire (find-node (overlay) "li") "click")
    (fire (find-node root "span" :class "ui-pane ui-title-pane") "contextmenu")
    (format t "menu of the status: ~S, wrap: ~S~%" (mapcar #'node-text (find-nodes (overlay) "li"))
            (editor-wrap editor))
    (fire (find-node (overlay) "li") "click")
    ;; what a menu bar outside the page shows
    (format t "application menus: ~S~%"
            (mapcar (lambda (menu)
                      (cons (car menu)
                            (mapcar (lambda (item)
                                      (if (menu-item-p item)
                                          (list (menu-item-label item) (menu-item-enabled item)
                                                (menu-item-checked item)
                                                (length (menu-item-items item)))
                                          item))
                                    (cdr menu))))
                    (application-menus)))
    (quit-interface editor)
    (format t "after quit: ~S~%" (mapcar #'car (application-menus)))))

;;; ---- windows: interfaces above the application

(define-interface note-window ()
  ()
  (:panes (text title-pane :text "a note"))
  (:default-initargs :title "Note"))

(flet ((frames ()
         (mapcar (lambda (node) (getf (second (to-sexp node)) :style))
                 (remove-if-not (lambda (node)
                                  (search "ui-top-window" (getf (second (to-sexp node)) :class "")))
                                (find-nodes (overlay) "div"))))
       (classes ()
         (mapcar (lambda (node) (getf (second (to-sexp node)) :class))
                 (remove-if-not (lambda (node)
                                  (search "ui-top-window" (getf (second (to-sexp node)) :class "")))
                                (find-nodes (overlay) "div")))))
  (let ((a (display (make-instance 'note-window) :window t :x 10 :y 20 :width 300 :height 200))
        (b (display (make-instance 'note-window :title "Second"
                                                :destroy-callback (lambda (interface)
                                                                    (format t "closed ~A~%" (interface-title interface))))
                    :window t)))
    (flush)
    (format t "~&~%== windows~%")
    (show "a window" (find-node (overlay) "div"))
    (format t "frames: ~S~%classes: ~S~%" (frames) (classes))
    ;; moving by the title, resizing at the corner
    (let ((title (find-node (overlay) "header")))
      (fire title "pointerdown" '(:clientx 100 :clienty 100))
      (fire title "pointermove" '(:clientx 150 :clienty 90))
      (fire title "pointerup")
      (fire title "pointermove" '(:clientx 500 :clienty 500)))
    (let ((corner (find-node (overlay) "div" :class "ui-window-resize")))
      (fire corner "pointerdown" '(:clientx 0 :clienty 0))
      (fire corner "pointermove" '(:clientx 40 :clienty -500))
      (fire corner "pointerup"))
    (format t "moved and resized: ~S, on top: ~S~%" (first (frames)) (classes))
    (format t "window: ~S~%" (let ((window (interface-window a)))
                               (list (window-x window) (window-y window) (window-width window)
                                     (window-height window))))
    ;; maximizing, arranging
    (fire (find-node (overlay) "header") "dblclick")
    (format t "maximized: ~S ~S~%" (first (classes)) (first (frames)))
    (tile-windows)
    (flush)
    (format t "tiled: ~S~%" (frames))
    (cascade-windows)
    (raise-interface b)
    (flush)
    (format t "cascaded: ~S~%" (frames))
    (format t "on the screen: ~S~%" (mapcar #'interface-title (subseq *interfaces* 0 2)))
    ;; closing
    (fire (find-node (overlay) "button" :class "ui-window-button ui-window-close" :index 1) "click")
    (quit-interface a)
    (flush)
    (format t "windows left: ~D, on the screen: ~S~%" (length (frames))
            (and (or (member a *interfaces*) (member b *interfaces*)) t))))

;;; windows of the system: a backend each, the state shared

(defstate *shared-text* "one")

(define-interface shared-view ()
  ()
  (:panes
   (text title-pane :text (computed *shared-text*))
   (change push-button :text "Change"
           :callback (lambda (data interface)
                       (declare (ignore data interface))
                       (setf *shared-text* "three"))))
  (:default-initargs :title "Shared"))

(let* ((*backend* (make-instance 'sexp-backend :system-windows t))
       (root (make-root))
       (main (display (make-instance 'shared-view) :container root))
       (closed '()))
  (backend-log *backend*)
  (let* ((second (display (make-instance 'shared-view
                                         :title "Second" :best-width 300 :best-height 200
                                         :confirm-destroy-function
                                         (lambda (interface) (declare (ignore interface))
                                           (push :asked closed) t)
                                         :destroy-callback
                                         (lambda (interface) (declare (ignore interface))
                                           (push :destroyed closed)))
                          :window :system :x 40 :y 50))
         (window (first (backend-system-windows *backend*))))
    (format t "~&~%== windows of the system~%")
    (format t "opened: ~S, in a window above: ~S~%" (backend-log *backend*)
            (and (interface-window second) t))
    (show "the window" (system-window-root window))
    (format t "its title: ~S~%" (remove :title (backend-log window) :key #'first :test-not #'eq))
    (setf *shared-text* "two")
    (flush)
    (format t "both follow: ~S ~S~%" (node-text root) (node-text (system-window-root window)))
    ;; its listeners run with its backend
    (fire (find-node (system-window-root window) "button") "click")
    (format t "changed in the window: ~S ~S~%" (node-text root) (node-text (system-window-root window)))
    ;; a dialog and a window above the application opened there are shown there
    (let ((*backend* window))
      (display-dialog (make-instance 'note-window :title "In the window"))
      (display (make-instance 'note-window :title "Above, in the window") :window t))
    (flush)
    (format t "dialogs: ~D in the window, ~D in the main one; windows above: ~D, ~D~%"
            (length (find-nodes (overlay-container window) "dialog"))
            (length (find-nodes (overlay-container *backend*) "dialog"))
            (length (find-nodes (overlay-container window) "div" :class "ui-top-window ui-active"))
            (length (find-nodes (overlay-container *backend*) "div" :class "ui-top-window ui-active")))
    (raise-interface second)
    (format t "raised: ~S~%" (backend-log *backend*))
    ;; QUIT-INTERFACE (the close button of the window) asks, closes it and what is in it
    (format t "quit: ~S, ~S~%" (quit-interface second) (reverse closed))
    (format t "closed: ~S, windows ~S, system window ~S, dialogs ~D, on the screen ~S~%"
            (backend-log *backend*) (backend-system-windows *backend*)
            (interface-system-window second) (length ui::*dialogs*)
            (and (member second *interfaces*) t))
    (setf *shared-text* "four")
    (flush)
    (format t "the main one follows still: ~S~%" (node-text root)))
  (quit-interface main))

;;; a backend without windows of the system: :SYSTEM is a window above the application
(let ((interface (display (make-instance 'note-window :title "Fallback") :window :system)))
  (format t "fallback: ~S ~S~%" (and (interface-window interface) t)
          (interface-system-window interface))
  (quit-interface interface)
  (flush)
  (backend-log *backend*))

;;; a docking layout

(let* ((root (make-root))
       (layout (make-instance 'docking-layout
                              :description (list (list "Files" (make-instance 'title-pane :text "the files"))
                                                 (list "Notes" (make-instance 'title-pane :text "the notes"))))))
  (contain layout :container root)
  (show "docking" root)
  (fire (find-node root "button") "click")
  (format t "docked: ~S, in windows: ~S~%"
          (mapcar #'node-text (find-nodes root "section"))
          (mapcar #'node-text (find-nodes (overlay) "span" :class "ui-window-name")))
  (fire (find-node (overlay) "button" :class "ui-window-button ui-window-close") "click")
  (format t "docked again: ~S~%" (mapcar #'node-text (find-nodes root "section"))))

;;; ---- stream panes

(let* ((pane (make-instance 'stream-pane))
       (root (make-root))
       (ada (make-instance 'person :name "Ada")))
  (contain pane :container root)
  (format pane "Hello, ~A!~%" "stream")
  (format pane "~D + ~D = ~D" 1 2 3)
  (flush)
  (show "a stream pane" root)
  (backend-log *backend*)
  (terpri pane)
  (write-string "first: " pane)
  (present ada 'person :stream pane)
  (with-output-as-presentation (pane 42 'integer)
    (format pane " and ~R" 42))
  (with-text-style (pane :bold t :color "red")
    (princ " !" pane))
  (fresh-line pane)
  (formatting-table (pane)
    (dolist (row '(("Ada" 36) ("Grace" 85)))
      (formatting-row (pane)
        (formatting-cell (pane) (princ (first row) pane))
        (formatting-cell (pane :align :right) (princ (second row) pane)))))
  (formatting-item-list (pane :columns 2)
    (dolist (item '(a b c))
      (formatting-cell (pane) (prin1 item pane))))
  (write-markup pane (lambda () (html (:hr))))
  (flush)
  (show-log "more output: only what is new")
  (show "a stream pane with records" root)
  ;; the presentations are presentations
  (fire (find-node root "span" :class "ui-presentation") "click")
  (format t "log: ~S~%" (first *log*))
  (window-clear pane)
  (flush)
  (show "cleared" root))

;;; a display function: the pane follows the state

(let* ((pane (make-instance 'stream-pane
                            :display-function (lambda (pane)
                                                (format pane "~D people:" (length *people*))
                                                (dolist (person *people*)
                                                  (write-char #\Space pane)
                                                  (present person 'person :stream pane)))))
       (root (make-root)))
  (contain pane :container root)
  (format t "~&~%== a display function~%~S~%" (node-text root))
  (setf *people* (append *people* (list (make-instance 'person :name "Zed"))))
  (flush)
  (format t "~S~%" (node-text root)))

;;; ---- the interactor

(defmethod accept-from-string ((name (eql 'person)) type string)
  (let ((person (find string *people* :key #'person-name :test #'string-equal)))
    (values person (and person t))))

(defmethod presentation-type-choices ((name (eql 'person)) type)
  (mapcar #'person-name *people*))

(define-command (greet :label "Greet…") ((person 'person) (times 'integer :prompt "How often?"))
  (dotimes (i times) (format t "Hello, ~A! " (person-name person)))
  (terpri))

(let* ((pane (make-instance 'interactor-pane))
       (root (make-root)))
  (contain pane :container root)
  (flet ((line () (find-node root "input"))
         (typed (text) (fire (find-node root "input") "input" (list :value text)))
         (key (key) (fire (find-node root "input") "keydown" (list :key key)))
         (output () (node-text (find-node root "div" :class "ui-stream-output")))
         (prompt () (node-text (find-node root "span" :class "ui-interactor-prompt")))
         (completions () (mapcar #'node-text (find-nodes root "li"))))
    (declare (ignorable #'line))
    (format t "~&~%== the interactor~%")
    (show "empty" root)
    ;; completion of the name of a command
    (typed "re")
    (format t "completions: ~S~%" (completions))
    (key "Tab")
    (format t "after Tab: ~S~%" (getf (second (to-sexp (find-node root "input"))) :value))
    ;; a command with all its arguments: what it prints is in the pane
    (typed "greet eve 2")
    (key "Enter")
    (format t "output: ~S~%" (output))
    ;; completion of an argument
    (typed "Greet z")
    (format t "completions: ~S~%" (completions))
    (key "Tab")
    (format t "after Tab: ~S~%" (getf (second (to-sexp (find-node root "input"))) :value))
    ;; a missing argument is asked for in the line (and the bar of ACCEPT is not shown)
    (key "Enter")
    (format t "prompt: ~S, accepting: ~S, bar: ~D~%" (prompt) (accepting-p)
            (length (find-nodes (overlay) "div" :class "ui-accept-bar")))
    (typed "many")
    (key "Enter")
    (typed "1")
    (key "Enter")
    (format t "prompt: ~S~%output: ~S~%" (prompt) (output))
    ;; an argument can also be clicked: the presentations of the output
    (typed "Remove")
    (key "Enter")
    (format t "prompt: ~S~%" (prompt))
    (window-clear pane)
    (present (find "Zed" *people* :key #'person-name :test #'equal) 'person :stream pane)
    (flush)
    (fire (find-node root "span" :class "ui-presentation ui-acceptable") "click")
    (format t "people: ~S~%" (mapcar #'person-name *people*))
    ;; errors of the line, the history
    (typed "frobnicate")
    (key "Enter")
    (typed "greet nobody")
    (key "Enter")
    (typed "paint \"red\"")
    (key "Enter")
    (format t "output: ~S~%log: ~S~%" (output) (first *log*))
    (key "ArrowUp")
    (key "ArrowUp")
    (format t "history: ~S~%" (getf (second (to-sexp (find-node root "input"))) :value))
    (key "Escape"))
  (quit-interface pane)
  (format t "interactors left: ~D, command output: ~S~%" (length ui::*interactors*) *command-output*))

;;; ---- a virtual list: only the rows in view are on the display

(defstate *virtual-items* (loop for i below 1000 collect (format nil "item ~D" i)))

(defcomponent virtual-demo ()
  (virtual-list *virtual-items* (lambda (item i) (declare (ignore i)) (:li :class "row" item))
                :class "rows" :body-tag "ul" :row-height 20 :overscan 4))

(defun show-rows (title root)
  (let ((rows (find-nodes root "li")))
    (format t "~&-- ~A: ~D rows, ~S .. ~S, body ~S~%" title (length rows)
            (and rows (node-text (first rows))) (and rows (node-text (first (last rows))))
            (getf (ui::snode-props (find-node root "ul")) :style))))

(defun count-log (&rest operations)
  (let ((log (backend-log *backend*)))
    (mapcar (lambda (operation) (count operation log :key #'first)) operations)))

(let ((root (make-root)))
  (mount (virtual-demo) root)
  ;; (the window of the backend is 600 px tall: 30 rows, and 4 more below)
  (show-rows "mounted" root)
  (backend-log *backend*)
  (fire (find-node root "div") "scroll" '(:scrolltop 2000 :clientheight 200))
  (show-rows "scrolled to 2000" root)
  (backend-log *backend*)
  (fire (find-node root "div") "scroll" '(:scrolltop 2030 :clientheight 200))
  (format t "scrolled by 30 px: (created removed) ~S~%" (count-log :create :remove))
  (show-rows "scrolled to 2030" root)
  (fire (find-node root "div") "scroll" '(:scrolltop 2035 :clientheight 200))
  (format t "scrolled by 5 px: ~S~%" (backend-log *backend*))
  (setf *virtual-items* (subseq *virtual-items* 0 50))
  (flush)
  (show-rows "50 items" root)
  (setf *virtual-items* (list "only"))
  (flush)
  (show-rows "1 item" root)
  (setf *virtual-items* '())
  (flush)
  (show-rows "no items" root))

(let* ((list (make-instance 'list-panel :items (loop for i below 500 collect i) :virtual t
                                        :row-height 25))
       (root (make-root)))
  (contain list :container root)
  (let ((scroller (find-node root "div" :class "ui-pane ui-virtual-list ui-list-panel")))
    (format t "~&scroller: ~S~%" (remove-if (lambda (x) (functionp x)) (ui::snode-props scroller)))
    (format t "first row: ~S~%" (to-sexp (find-node root "li")))
    (show-rows "list-panel" root)
    (backend-log *backend*)
    (fire scroller "keydown" '(:key "End"))
    (format t "End: ~S, scrolled: ~S~%" (choice-selected-item list)
            (remove :call (backend-log *backend*) :key #'first :test-not #'eq))
    (show-rows "after End" root)
    (format t "selected: ~S~%" (mapcar #'node-text (find-nodes root "li" :class "ui-item selected")))
    (fire scroller "keydown" '(:key "ArrowUp"))
    (format t "ArrowUp: ~S, scrolled: ~S~%" (choice-selected-item list)
            (remove :call (backend-log *backend*) :key #'first :test-not #'eq))
    (fire scroller "scroll" '(:scrolltop 12000 :clientheight 100))
    (backend-log *backend*)
    (fire scroller "keydown" '(:key "Home"))
    (format t "Home: ~S, scrolled: ~S~%" (choice-selected-item list)
            (remove :call (backend-log *backend*) :key #'first :test-not #'eq))
    (show-rows "after Home" root)
    (fire scroller "keydown" '(:key "ArrowDown"))
    (fire scroller "keydown" '(:key "ArrowDown"))
    (fire scroller "keydown" '(:key "ArrowDown"))
    (fire scroller "keydown" '(:key "ArrowDown"))
    (format t "ArrowDown 4 times: ~S, scrolled: ~S~%" (choice-selected-item list)
            (remove :call (backend-log *backend*) :key #'first :test-not #'eq))
    (fire (find-node root "li" :index 2) "click")
    (format t "clicked: ~S~%" (choice-selected-item list))))

;;; ---- the end of the application: QUIT-APPLICATION, confirm functions,
;;; the main window (INTERFACE-DISPLAYED), files

(defclass window-backend (sexp-backend) ())

(defmethod interface-displayed ((backend window-backend) interface container)
  (declare (ignore container))
  (format t "displayed: ~S ~S x ~S, icon ~S~%" (interface-title interface)
          (interface-best-width interface) (interface-best-height interface) (interface-icon interface))
  t)

(defmethod end-application ((backend window-backend))
  (format t "end-application~%"))

(define-interface notes ()
  ((dirty :initform t :accessor notes-dirty))
  (:panes (text text-input-pane))
  (:default-initargs :title "Notes" :best-width 800 :best-height 600 :icon "notes.png"
                     :confirm-destroy-function
                     (lambda (interface)
                       (format t "confirm ~S~%" (interface-title interface))
                       (if (notes-dirty interface)
                           (progn
                             ;; ask, then quit later
                             (prompt-for-confirmation "Discard the changes?"
                                                      :continuation
                                                      (lambda (yes okp)
                                                        (when (and yes okp)
                                                          (setf (notes-dirty interface) nil)
                                                          (quit-application :confirm t))))
                             nil)
                           t))
                     :destroy-callback (lambda (interface)
                                         (format t "destroyed ~S~%" (interface-title interface)))))

(let ((*backend* (make-instance 'window-backend))
      (root (make-root)))
  (let ((notes (display (make-instance 'notes) :container root)))
    (format t "main: ~S~%" (interface-main notes))
    (format t "quit-application :confirm t => ~S~%" (quit-application :confirm t))
    (flush)
    ;; "no": nothing happens
    (fire (find-node (overlay) "button" :index 0) "click")
    (format t "still there: ~S~%" (and (member notes *interfaces*) t))
    (quit-application :confirm t)
    (flush)
    ;; "yes": the continuation quits
    (fire (find-node (overlay) "button" :index 1) "click")
    (format t "gone: ~S, main: ~S~%" (not (member notes *interfaces*)) (interface-main notes)))
  ;; the global confirm function
  (let ((notes (display (make-instance 'notes) :container root))
        (*confirm-quit-function* (lambda () (format t "asked globally~%") nil)))
    (setf (notes-dirty notes) nil)
    (format t "refused: ~S~%" (quit-application :confirm t))
    (setf *confirm-quit-function* nil)
    ;; QUIT-INTERFACE confirms too, unless :FORCE; the main window ends the application
    (format t "quit-interface: ~S~%" (quit-interface notes)))
  (let ((notes (display (make-instance 'notes) :container root)))
    (format t "forced: ~S~%" (quit-interface notes :force t)))
  ;; without CONFIRM, nobody is asked
  (display (make-instance 'notes) :container root)
  (format t "quit-application: ~S~%" (quit-application)))

(let ((answers '()))
  (flet ((note (&rest values) (push values answers)))
    ;; the default dialog for a file name: a prompt for the path
    (format t "returned: ~S~%" (choose-file-to-save :continuation #'note :directory "/tmp"
                                                    :default-name "a.txt"))
    (flush)
    (format t "start: ~S~%" (getf (cadr (to-sexp (find-node (overlay) "input"))) :value))
    (fire (find-node (overlay) "button" :index 1) "click")
    (choose-file-to-open :continuation #'note :many t)
    (flush)
    (fire (find-node (overlay) "input") "input" '(:value "/tmp/b.txt"))
    (fire (find-node (overlay) "button" :index 1) "click")
    (choose-directory :continuation #'note)
    (flush)
    (abort-dialog)
    (format t "answers: ~S~%" (reverse answers))
    ;; files (the default backend keeps them in memory)
    (write-file "/tmp/a.txt" "hello")
    (format t "read: ~S ~S~%" (read-file "/tmp/a.txt") (read-file "/tmp/none.txt"))))

;;; ---- the message box, the data of the application, the recent documents

;; where the program can wait: a dialog of the page, whose button answers
(flet ((answer-with (thunk)
         (setf (backend-waiter *backend*) thunk)))
  (format t "~&~%== message box~%")
  (answer-with (lambda ()
                 (show "the message box" (overlay))
                 (fire (find-node (overlay) "button" :index 1) "click")))
  (format t "chosen: ~S~%" (message-box "Save the changes?" :detail "They are lost otherwise."
                                                           :buttons '("Save" "Discard" "Cancel")
                                                           :type "question"))
  ;; Escape: CANCEL (the last button by default)
  (answer-with (lambda () (fire (find-node (overlay) "dialog") "cancel")))
  (format t "cancelled: ~S~%" (message-box "Quit?" :buttons '("Quit" "Stay")))
  (answer-with (lambda () (fire (find-node (overlay) "dialog") "cancel")))
  (format t "cancel given: ~S~%" (message-box "Quit?" :buttons '("Stay" "Quit") :cancel 0))
  ;; one button, "OK"
  (answer-with (lambda () (fire (find-node (overlay) "button") "click")))
  (format t "ok: ~S, dialogs left: ~D~%" (message-box "Saved.") (length (find-nodes (overlay) "dialog")))
  (setf (backend-waiter *backend*) nil)
  ;; where it cannot: the dialog is shown, and CANCEL returned at once
  (format t "not waited: ~S~%" (message-box "Disk full" :type "error" :buttons '("Retry" "Cancel")))
  (flush)
  (format t "dialogs: ~D~%" (length (find-nodes (overlay) "dialog")))
  (fire (find-node (overlay) "button" :index 0) "click")
  (format t "dialogs after a button: ~D~%" (length (find-nodes (overlay) "dialog")))
  ;; the default data directory and recent documents: files kept for this run
  (write-file (user-data-file "settings.json") "{}")
  (format t "user data: ~S ~S~%" (user-data-file "settings.json")
          (read-file (user-data-file "settings.json")))
  (format t "recent: ~S~%" (add-recent-document "/tmp/a.txt")))

;;; files dropped on a pane from another application (:drop-callback)
(define-interface drop-target ()
  ((dropped :initform nil :accessor dropped))
  (:panes
   (box title-pane :text "drop here"
                   :drop-callback (lambda (pane paths)
                                    (setf (dropped (pane-interface pane)) paths)))
   (other title-pane :text "not here")))

(let* ((root (make-root))
       (interface (display (make-instance 'drop-target) :container root))
       (box (find-node root "span" :class "ui-pane ui-title-pane"))
       (other (find-node root "span" :class "ui-pane ui-title-pane" :index 1)))
  (format t "~&~%== files dropped on a pane~%")
  (fire box "dragover" '(:files ("/tmp/a.txt")))
  (fire box "drop" '(:files ("/tmp/a.txt" "/tmp/b.png")))
  (format t "dropped: ~S~%" (dropped interface))
  ;; (a drop of no files, and on a pane without :drop-callback)
  (setf (dropped interface) nil)
  (fire box "drop" '())
  (format t "listener of the other: ~S, dropped: ~S~%"
          (and (assoc "drop" (ui::snode-listeners other) :test #'string=) t) (dropped interface))
  (quit-interface interface))
