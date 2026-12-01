;;;; todo.lisp — a TODO list that runs in the browser
;;;;
;;;; The whole application is Lisp compiled to WebAssembly, written with the
;;;; UI framework (ui/): the state is CLOS objects and DEFSTATE variables, and
;;;; the components follow them — no code here updates the page.
;;;; Build with examples/todo/build.sh and open build/todo/index.html.
;;;; The same program is a desktop application (examples/todo/build-desktop.sh,
;;;; in the Electron shell ui/electron), where it saves to a file and its
;;;; commands are in the menu bar.  It uses nothing but the framework, so it
;;;; also runs on other backends: Clairn draws it as a native program
;;;; (Clairn's docs/gui-engine.md).  Its look is todo.css.

(defpackage "TODO"
  (:use "CL" "UI"))

(in-package "TODO")

;;; ------------------------------------------------------------------
;;; State

(defmodel todo ()
  ((text :initarg :text :accessor todo-text)
   (done :initarg :done :initform nil :accessor todo-done)))

(defstate *todos* nil "The tasks, oldest first.")
(defstate *filter* :all "One of :ALL, :ACTIVE and :DONE.")
(defstate *file* nil "In the desktop app, the path of the list file (NIL: none).")

(defun visible-todos ()
  (ecase *filter*
    (:all *todos*)
    (:active (remove-if #'todo-done *todos*))
    (:done (remove-if-not #'todo-done *todos*))))

(defun add-todo (text)
  (setf *todos* (append *todos* (list (make-instance 'todo :text text)))))

;;; ------------------------------------------------------------------
;;; Persistence, as JSON: in a file in the desktop application
;;; (ui/desktop.lisp), otherwise where the backend keeps texts
;;; (STORED-TEXT: localStorage in a browser)

(defparameter +storage-key+ "clysm-todo")
(defparameter +filters+ '(("TODO リスト" "json")))

;;; the JSON of the lists: an array of objects with "text" and "done"

(defun write-json-string (string out)
  (write-char #\" out)
  (loop for c across string
        do (case c
             (#\" (write-string "\\\"" out))
             (#\\ (write-string "\\\\" out))
             (#\Newline (write-string "\\n" out))
             (#\Return (write-string "\\r" out))
             (#\Tab (write-string "\\t" out))
             (t (if (< (char-code c) 32)
                    (format out "\\u~4,'0X" (char-code c))
                    (write-char c out)))))
  (write-char #\" out))

(defun todos-json ()
  (with-output-to-string (out)
    (write-char #\[ out)
    (loop for (todo . more) on *todos*
          do (write-string "{\"text\":" out)
             (write-json-string (todo-text todo) out)
             (format out ",\"done\":~:[false~;true~]}" (todo-done todo))
             (when more (write-char #\, out)))
    (write-char #\] out)))

(defun read-json (string)
  "The value of the JSON text STRING: objects as alists, arrays as lists,
true, false and null as :TRUE, :FALSE and :NULL.  Signals an error if it is not JSON."
  (let ((i 0) (n (length string)))
    (labels ((peek () (and (< i n) (char string i)))
             (skip () (loop while (and (< i n) (member (char string i) '(#\Space #\Tab #\Newline #\Return)))
                            do (incf i)))
             (expect (c) (skip) (unless (eql (peek) c) (error "JSON: ~A expected" c)) (incf i))
             (literal (word value)
               (unless (and (<= (+ i (length word)) n) (string= word string :start2 i :end2 (+ i (length word))))
                 (error "JSON: bad literal"))
               (incf i (length word))
               value)
             (str ()
               (expect #\")
               (with-output-to-string (out)
                 (loop (let ((c (peek)))
                         (incf i)
                         (case c
                           ((nil) (error "JSON: unterminated string"))
                           (#\" (return))
                           (#\\ (let ((e (peek)))
                                   (incf i)
                                   (case e
                                     (#\n (write-char #\Newline out))
                                     (#\r (write-char #\Return out))
                                     (#\t (write-char #\Tab out))
                                     (#\b (write-char (code-char 8) out))
                                     (#\f (write-char (code-char 12) out))
                                     (#\u (write-char (code-char (parse-integer string :start i :end (+ i 4) :radix 16)) out)
                                      (incf i 4))
                                     (t (write-char e out)))))
                           (t (write-char c out)))))))
             (value ()
               (skip)
               (case (peek)
                 (#\" (str))
                 (#\{ (incf i)
                  (skip)
                  (if (eql (peek) #\}) (progn (incf i) '())
                      (loop collect (let ((key (str))) (expect #\:) (cons key (value)))
                            do (skip)
                            until (eql (peek) #\})
                            do (expect #\,)
                            finally (incf i))))
                 (#\[ (incf i)
                  (skip)
                  (if (eql (peek) #\]) (progn (incf i) (list :array))
                      (cons :array
                            (loop collect (value)
                                  do (skip)
                                  until (eql (peek) #\])
                                  do (expect #\,)
                                  finally (incf i)))))
                 (#\t (literal "true" :true))
                 (#\f (literal "false" :false))
                 (#\n (literal "null" :null))
                 (t (let ((start i))
                      (loop while (and (peek) (find (peek) "+-0123456789.eE")) do (incf i))
                      (when (= start i) (error "JSON: unexpected text"))
                      (read-from-string string t nil :start start :end i))))))
      (prog1 (value)
        (skip)
        (when (< i n) (error "JSON: text after the value"))))))

(define-condition not-a-todo-list (error)
  ((path :initarg :path :initform nil :reader not-a-todo-list-path))
  (:report (lambda (condition stream)
             (format stream "~@[~A は~]TODOリストではありません。" (not-a-todo-list-path condition)))))

(defun parse-todos (json &optional path)
  "The tasks of a saved list; the error NOT-A-TODO-LIST unless JSON is one."
  (flet ((fail () (error 'not-a-todo-list :path path)))
    (let ((array (handler-case (read-json json)
                   (error () (fail)))))
      (unless (and (consp array) (eq (car array) :array)) (fail))
      (loop for item in (cdr array)
            for text = (and (listp item) (cdr (assoc "text" item :test #'equal)))
            unless (stringp text) do (fail)
            collect (make-instance 'todo :text text
                                         :done (eq (cdr (assoc "done" item :test #'equal)) :true))))))

(defun save ()
  "Called (by AUTORUN) whenever the tasks or the file have changed."
  (let ((json (todos-json)) (file *file*))
    (cond ((not (desktop-p))
           (store-text *backend* +storage-key+ json))
          (file
           ;; if the file cannot be written, the user chooses what to do
           (restart-case (write-file file json)
             (retry ()
               :report "もう一度保存する"
               (save))
             (save-elsewhere ()
               :report "別の場所に保存する…"
               (save-list-as)))))))

;;; the desktop application remembers the file of the list in its settings

(defun settings-file () (user-data-file "settings.json"))

(defun last-file ()
  (or (let ((text (read-file (settings-file))))
        (and text
             (ignore-errors
              (let* ((settings (read-json text))
                     (file (and (listp settings) (cdr (assoc "file" settings :test #'equal)))))
                (and (stringp file) file)))))
      (user-data-file "todos.json")))

(defun use-file (path)
  (setf *file* path)
  (add-recent-document path)
  (ignore-errors
   (write-file (settings-file)
               (with-output-to-string (out)
                 (write-string "{\"file\":" out)
                 (write-json-string path out)
                 (write-string "}" out)))))

(defun load-file (path)
  "Show the list in the file PATH (an empty one if there is no such file)."
  (let ((text (read-file path)))
    (setf *todos* (and text (parse-todos text path))
          *file* path)))

(defun load-todos ()
  (if (desktop-p)
      ;; if this fails the list has no file: the file is left alone
      (load-file (last-file))
      (let ((json (stored-text *backend* +storage-key+)))
        (when (stringp json)
          (ignore-errors (setf *todos* (parse-todos json)))))))

;;; ------------------------------------------------------------------
;;; Commands: called from the buttons, the menu bar of the desktop
;;; application, their keys, or the REPL

(define-command (new-list :menu "ファイル" :label "新しいリスト…" :key "CmdOrCtrl+N"
                          :enabled (desktop-p))
    ()
  (let ((path (choose-file-to-save :title "新しいリスト" :default-name "todo.json"
                                   :filters +filters+)))
    (when path
      (setf *todos* nil)
      (use-file path))))

(define-command (open-list :menu "ファイル" :label "開く…" :key "CmdOrCtrl+O"
                           :enabled (desktop-p))
    ()
  (let ((path (choose-file-to-open :filters +filters+)))
    (when path
      (restart-case (progn (load-file path)
                           (use-file path))
        (choose-another ()
          :report "別のファイルを選ぶ…"
          (open-list))))))

(define-command (save-list-as :menu "ファイル" :label "名前を付けて保存…" :key "CmdOrCtrl+Shift+S"
                              :enabled (desktop-p))
    ()
  (let ((path (choose-file-to-save :title "名前を付けて保存" :default-name "todo.json"
                                   :filters +filters+)))
    (when path (use-file path))))

(define-command (complete-all :menu "リスト" :label "すべて完了にする"
                              :enabled (notevery #'todo-done *todos*))
    ()
  (dolist (todo *todos*) (setf (todo-done todo) t)))

(define-command (clear-completed :menu "リスト" :label "完了済みを削除"
                                 :key "CmdOrCtrl+Shift+Backspace"
                                 :enabled (some #'todo-done *todos*))
    ()
  (setf *todos* (remove-if #'todo-done *todos*)))

(define-command delete-todo (todo)
  (setf *todos* (remove todo *todos*)))

(defun file-name (path)
  (subseq path (1+ (or (position-if (lambda (c) (member c '(#\/ #\\))) path :from-end t) -1))))

;;; ------------------------------------------------------------------
;;; Components

(defun event-key (event)
  (event-get *backend* event "key"))

(defun enter-key-p (event)
  (and (equal (event-key event) "Enter")
       (not (event-get *backend* event "isComposing"))))  ; not the Enter that confirms IME input

(defun input-text (event)
  (string-trim " " (or (event-target-get *backend* event "value") "")))

(defun focus (node)
  (node-call *backend* node "focus"))

(defstate *new-text* "" "What is typed in the field of a new task.")

(defcomponent todo-item (todo &state (editing nil))
  (flet ((commit (event)
           (when editing
             (setf editing nil)
             (let ((text (input-text event)))
               (if (zerop (length text))
                   (delete-todo todo)
                   (setf (todo-text todo) text))))))
    (:li :class (if (todo-done todo) "item done" "item")
      (:input :type "checkbox" :checked (todo-done todo)
              :on-change (lambda (e)
                           (declare (ignore e))
                           (setf (todo-done todo) (not (todo-done todo)))))
      (if editing
          (:input :class "edit" :value (todo-text todo)
                  :on-mount #'focus
                  :on-keydown (lambda (e)
                                (cond ((enter-key-p e) (commit e))
                                      ((equal (event-key e) "Escape") (setf editing nil))))
                  :on-blur #'commit)
          (:span :class "text" :title "ダブルクリックで編集"
                 :on-dblclick (lambda (e) (declare (ignore e)) (setf editing t))
                 (todo-text todo)))
      (:button :class "delete" :title "削除" :on-click (command delete-todo todo)
               "×"))))

(defcomponent filter-button (filter label)
  (:button :class (if (eq filter *filter*) "filter selected" "filter")
           :on-click (lambda (e) (declare (ignore e)) (setf *filter* filter))
           label))

(defcomponent note ()
  (:p :class "note" :id "note"
    "ダブルクリックで編集 ・ "
    (cond ((not (desktop-p)) "データはこの環境に保存されます")
          (*file* (format nil "保存先: ~A" *file*))
          (t "保存先がありません（ファイル → 名前を付けて保存）"))))

(defcomponent app ()
  (let ((visible (visible-todos))
        (active (count-if-not #'todo-done *todos*)))
    (:main
      (:h1 "TODO")
      (:p :class "sub" "Common Lisp (Clysm) で動いています")
      (:div :class "card"
        (:div :class "entry"
          (:input :type "checkbox" :id "toggle-all" :title "すべて完了/未完了にする"
                  :checked (and *todos* (zerop active))
                  :on-change (lambda (e)
                               (let ((done (and (event-target-get *backend* e "checked") t)))
                                 (dolist (todo *todos*) (setf (todo-done todo) done)))))
          (:input :type "text" :id "new" :placeholder "やることを入力して Enter"
                  :autocomplete "off" :value *new-text*
                  :on-mount #'focus
                  :on-input (lambda (e)
                              (setf *new-text* (or (event-target-get *backend* e "value") "")))
                  :on-keydown (lambda (e)
                                (when (enter-key-p e)
                                  (let ((text (input-text e)))
                                    (when (plusp (length text))
                                      (add-todo text)
                                      (setf *new-text* "")))))))
        (:ul :id "list"
          (mapcar (lambda (todo) (keyed todo (todo-item todo))) visible))
        (:p :id "empty" :hidden (and visible t)
          (ecase *filter*
            (:all "タスクはまだありません")
            (:active "未完了のタスクはありません")
            (:done "完了したタスクはありません")))
        (:footer :id "footer" :hidden (null *todos*)
          (:span :id "count" (format nil "残り ~D 件" active))
          (:span :id "filters"
            (filter-button :all "すべて")
            (filter-button :active "未完了")
            (filter-button :done "完了"))
          (:button :id "clear" :hidden (not (command-enabled-p 'clear-completed))
                   :on-click (command clear-completed)
                   "完了済みを削除")))
      (note))))

;;; ------------------------------------------------------------------
;;; Startup

(defun update-title ()
  (set-title *backend*
          (format nil "~@[~A — ~]TODO（残り ~D 件）"
                  (and *file* (file-name *file*))
                  (count-if-not #'todo-done *todos*))))

(setf *abort-label* "キャンセル")
(with-error-dialog (load-todos))
(mount (app) "#app")
(install-commands *backend* :edit-label "編集" :view-label "表示" :quit-label "終了")
;; from now on, every change of the tasks is saved and shown in the title
(autorun #'save)
(autorun #'update-title)
