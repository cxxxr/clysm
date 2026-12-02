;;;; desktop.lisp — the UI backend for the desktop application (Electron)
;;;;
;;;; ui/electron/ is an Electron shell that shows a page; when a program runs
;;;; in it, this file makes DESKTOP-BACKEND the backend: the DOM backend, plus
;;;; a menu bar built from the commands, native dialogs (also for errors) and
;;;; files.  In a browser this file does nothing, and DESKTOP-P is false.
;;;;
;;;; Compile it after dom.lisp.

(in-package "UI")

(defclass desktop-backend (dom-backend)
  ((api :initform (js:global "desktop") :reader desktop-api))
  (:documentation "The backend of a page in the desktop application (ui/electron): the
DOM backend with a native menu bar, native dialogs and files.  Loading
desktop.lisp makes it *BACKEND* when the program runs there."))

(defmethod native-menus-p ((backend desktop-backend)) t)

(defun desktop-call (name &rest arguments)
  "Call the function NAME of the shell (see ui/electron/main.js)."
  (apply #'js:call (desktop-api *backend*) "call" name arguments))

;;; files

(defmethod backend-read-file ((backend desktop-backend) path)
  (desktop-call "readFile" path))

(defmethod backend-write-file ((backend desktop-backend) path text)
  (let ((message (desktop-call "writeFile" path text)))
    (and (stringp message) message)))

(defmethod end-application ((backend desktop-backend))
  (desktop-call "quit"))

(defun user-data-file (name)
  "The path of the file NAME in the directory for the application's own data."
  (desktop-call "userDataFile" name))

(defun add-recent-document (path)
  "Add the file PATH to the recent documents of the system (the menu of the
application in the dock or the task bar)."
  (desktop-call "addRecentDocument" path))

;;; the clipboard: the shell's, which (unlike the page's) does not need the
;;; window to have the focus

(defmethod write-clipboard ((backend desktop-backend) text)
  (desktop-call "writeClipboard" text)
  text)

(defmethod read-clipboard ((backend desktop-backend) continuation)
  (let ((text (desktop-call "readClipboard")))
    (funcall continuation (and (stringp text) text))))

;;; dialogs

(defmethod choose-file ((backend desktop-backend) continuation &key accept)
  (declare (ignore accept))
  (let ((path (choose-file-to-open)))
    (if path
        (funcall continuation path (read-file path))
        (funcall continuation nil nil))))

(defun file-filters (filters)
  ;; ((name extension...)...)
  (mapcar (lambda (filter) (js:object "name" (car filter) "extensions" (cdr filter)))
          filters))

(defmethod choose-file-name ((backend desktop-backend) continuation
                             &key operation title filters directory default-name many)
  ;; (the shell waits for the answer)
  (let* ((path (ecase operation
                 (:open (desktop-call "openDialog" (js:object "title" title "filters" (file-filters filters)
                                                              "defaultPath" directory)))
                 (:directory (desktop-call "openDialog" (js:object "title" title "directory" t
                                                                   "defaultPath" directory)))
                 (:save (desktop-call "saveDialog" (js:object "title" title "defaultName" default-name
                                                              "defaultPath" directory
                                                              "filters" (file-filters filters))))))
         (answer (and (stringp path) (if many (list path) path))))
    (funcall continuation answer)
    answer))

(defun message-box (message &key detail (buttons '("OK")) (type "info") (cancel (1- (length buttons))))
  "Show MESSAGE (and DETAIL) with BUTTONS; return the index of the chosen
button (CANCEL, by default the last, if the box is closed).  TYPE is
\"info\", \"warning\", \"error\" or \"question\"."
  (desktop-call "messageBox" (js:object "message" message "detail" detail "buttons" buttons
                                        "type" type "cancelId" cancel)))

(defmethod choose-restart ((backend desktop-backend) condition restarts)
  (let ((message (princ-to-string condition)))
    (js:call (js:global "console") "error" message)
    (nth (message-box message :buttons (mapcar #'princ-to-string restarts) :type "error")
         restarts)))

;;; the menu bar

(defvar *menu-functions* nil "The functions of the items of the menu bar, by their ids.")

(defun menu-item-specification (item)
  (if (eq item :separator)
      (js:object "separator" t)
      (let ((id (length *menu-functions*)))
        (setf *menu-functions* (append *menu-functions* (list (menu-item-function item))))
        (js:object "id" id
                   "label" (menu-item-label item)
                   "key" (menu-item-key item)
                   "enabled" (if (menu-item-enabled item) t :false)
                   "checked" (case (menu-item-checked item)
                               (:none nil)
                               ((nil) :false)
                               (t t))
                   "items" (and (menu-item-items item)
                                (mapcar #'menu-item-specification (menu-item-items item)))))))

(defun menu-specification (labels)
  (setf *menu-functions* nil)
  (js:object
   "menus" (mapcar (lambda (menu)
                     (js:object "label" (car menu)
                                "items" (mapcar #'menu-item-specification (cdr menu))))
                   (application-menus))
   "labels" labels))

(defmethod install-commands ((backend desktop-backend) &key edit-label view-label quit-label)
  "Show the menus of the application (APPLICATION-MENUS: those of the
commands, or of the interfaces on the screen) in the menu bar, followed by
the standard Edit and View menus (titled EDIT-LABEL and VIEW-LABEL; the first
menu ends with Quit, QUIT-LABEL).  The menu bar follows the state the menus
read: what there is and whether it is enabled or checked."
  ;; the keys of what is in the menus are those of the menu items
  (install-command-keys backend
                        :command-predicate (lambda (command) (null (command-menu command)))
                        :handlers nil)
  (let ((*backend* backend))
    (js:call (desktop-api backend) "onMenu"
             (lambda (id)
               (let ((function (and (integerp id) (nth id *menu-functions*))))
                 (when function
                   (let ((*backend* backend))
                     (with-error-dialog (funcall function))
                     (flush))))
               nil))
    (autorun (lambda ()
               (desktop-call "setMenu"
                             (menu-specification (js:object "edit" edit-label "view" view-label
                                                            "quit" quit-label)))))))

(when (js:js-value-p (js:global "desktop"))
  (setf *backend* (make-instance 'desktop-backend)))
