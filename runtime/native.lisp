;;;; native.lisp — the host of a native program (native/, docs/NATIVE.md)
;;;;
;;;; A program compiled for the native back end has :CLYSM-NATIVE in its
;;;; features; there the functions of the host that the other files of the
;;;; runtime ask of JavaScript (Node.js's fs and process) are these, which
;;;; call the C library (SYS::%C-CALL, src/prims.lisp; the helpers of
;;;; native/rt/posix.c).  A function of JavaScript called in a native program
;;;; signals an error (%NATIVE-HOST-ERROR).

;;; (also in the WebAssembly runtime: the image that builds a native program
;;; loads CFFI's callbacks, contrib/cffi/cffi-clysm.lisp)
(defvar *%c-callbacks* nil
  "NIL, or a table: the address of a callback of C (SYS::%C-CALLBACK) -> the Lisp function it
calls, with the address of its frame: 8 octets for the result, then the
arguments, 8 octets each.")

(defun %register-c-callback (address function)
  "Register FUNCTION for the callback of C at ADDRESS (0, which is not
registered, in the image that builds a native program); ADDRESS."
  (unless (eql address 0)
    (setf (gethash address (or *%c-callbacks* (setq *%c-callbacks* (make-hash-table)))) function))
  address)


;;; The threads of the OS (docs/OS-THREADS.md), exported in every image: the
;;; image that compiles a native program reads its source (SYS:MAKE-MAILBOX)
;;; though it does not run them.
(export '(make-os-thread join-os-thread make-os-mutex os-mutex-lock os-mutex-unlock
          with-os-mutex destroy-os-mutex make-os-condition os-condition-wait
          os-condition-notify destroy-os-condition make-mailbox close-mailbox
          mailbox-fd mailbox-send mailbox-receive)
        (find-package "SYSTEM"))

;;; The environment and the end of the program, for programs (in every
;;; image: natively they call the C library, on Node.js its process).
(export '(getenv exit) (find-package "SYSTEM"))

;;; The signals of the system, for native programs (docs/NATIVE.md).
(export '(catch-signals wait-signal) (find-package "SYSTEM"))

(defun getenv (name)
  "The value of the environment variable NAME (a string), or NIL if it is not set."
  (%getenv name))

(defun exit (&key (code 0) abort)
  "End the program with the exit status CODE (an integer from 0 to 255).
Unless ABORT is true, the output of *STANDARD-OUTPUT* and *ERROR-OUTPUT* is
finished first.  Does not return."
  (unless abort
    (ignore-errors (finish-output *standard-output*))
    (ignore-errors (finish-output *error-output*)))
  (%exit code))


#+clysm-native
(progn

(defmacro %native-p ()
  "True in a native program, false when its module runs on Node.js (as when
it is built: src/preinit.lisp runs the runtime's toplevel forms there)."
  `(eql 1 (%c-op "native" "i()")))

(defun %native-callback (address frame)
  "Called by the callback of C at ADDRESS (native/wasm-c.lisp)."
  (when (zerop address)
    (return-from %native-callback (funcall (%c-op "object" "o(L)" frame))))
  (let ((f (and *%c-callbacks* (gethash address *%c-callbacks*))))
    (if f
        (funcall f frame)
        (error "no Lisp function for the callback at #x~X" address))
    nil))

(defun %native-host-error (k)
  "Called by the host function of the import K that a native program has not."
  (error "~A is not available in a native program (it needs JavaScript)"
         (%from-c-string (%c-call "rt_import_name" "p(I)" k))))

;;; ------------------------------------------------------------
;;; Strings of C
;;; ------------------------------------------------------------

(defun %c-string (string)
  "STRING as the octets of a C string (UTF-8, then a NUL), an octet vector
whose address (%C-DATA) a C function can be given while it is referred to."
  (let* ((s (string string))
         (n (length s))
         (len 0))
    (dotimes (i n)
      (let ((c (char-code (char s i))))
        (setq len (+ len (cond ((< c #x80) 1) ((< c #x800) 2) ((< c #x10000) 3) (t 4))))))
    (let ((v (%make-bytes (1+ len))) (j 0))
      (flet ((put (b) (%set-bytes-ref v j b) (setq j (1+ j))))
        (dotimes (i n)
          (let ((c (char-code (char s i))))
            (cond ((< c #x80) (put c))
                  ((< c #x800) (put (logior #xC0 (ash c -6))) (put (logior #x80 (logand c #x3F))))
                  ((< c #x10000)
                   (put (logior #xE0 (ash c -12))) (put (logior #x80 (logand (ash c -6) #x3F)))
                   (put (logior #x80 (logand c #x3F))))
                  (t (put (logior #xF0 (ash c -18))) (put (logior #x80 (logand (ash c -12) #x3F)))
                     (put (logior #x80 (logand (ash c -6) #x3F))) (put (logior #x80 (logand c #x3F)))))))
        (put 0))
      v)))

(defmacro %c-data (vector)
  "The address of the elements of the octet vector VECTOR (an object that does
not move: valid while VECTOR is referred to)."
  `(%c-op "data" "p(o)" ,vector))

(defun %from-c-string (address &optional free)
  "The Lisp string of the C string (UTF-8) at ADDRESS, or NIL for a null
pointer; FREE: the C string is then freed."
  (if (eql address 0)
      nil
      (let* ((n (%c-call "strlen" "L(p)" address))
             (v (%make-bytes n)))
        (%c-call "memcpy" "p(ppL)" (%c-data v) address n)
        (when free (%c-call "free" "v(p)" address))
        (%utf8-decode v 0 n))))

(defmacro %with-c-string ((var string) &body body)
  "BODY with VAR the address of STRING as a C string."
  (let ((v (gensym)))
    `(let* ((,v (%c-string ,string)) (,var (%c-data ,v)))
       (multiple-value-prog1 (progn ,@body) (%touch ,v)))))

(defun %touch (x) x)

;;; ------------------------------------------------------------
;;; Files (runtime/pathname.lisp and stream.lisp: the host's file system)
;;; ------------------------------------------------------------

(defun %host-fs () :native)

(defun %native-file-kind (name)
  "0: no file NAME, 1: a file, 2: a directory, 3: something else."
  (%with-c-string (p name) (%c-call "clysm_file_kind" "i(p)" p)))

(defun %file-exists-p (native) (/= 0 (%native-file-kind native)))

(defun %host-directory-p (fs native)
  (declare (ignore fs))
  (= 2 (%native-file-kind native)))

(defun %host-rename-file (old new)
  (%with-c-string (o old)
    (%with-c-string (n new)
      (= 0 (%c-call "rename" "i(pp)" o n)))))

(defun %native-realpath (name)
  (%with-c-string (p name) (%from-c-string (%c-call "clysm_realpath" "p(p)" p) t)))

(defun %fs-read-octets (fs name)
  (declare (ignore fs))
  (%with-c-string (p name)
    (let ((size (%c-call "clysm_file_size" "l(p)" p)))
      (and (>= size 0)
           (/= 2 (%c-call "clysm_file_kind" "i(p)" p))
           (let* ((v (%make-bytes size))
                  (n (%c-call "clysm_read_file" "l(ppl)" p (%c-data v) size)))
             (cond ((< n 0) nil)
                   ((= n size) v)
                   (t (subseq v 0 n))))))))

(defun %fs-write-octets (fs name octets n)
  (declare (ignore fs))
  (let ((v (if (%bytes-p octets)
               octets
               (let ((b (%make-bytes n))) (dotimes (i n b) (%set-bytes-ref b i (aref octets i)))))))
    (%with-c-string (p name)
      (= 0 (%c-call "clysm_write_file" "i(ppl)" p (%c-data v) n)))))

(defun %truename-or-nil (x)
  (let* ((p (%fs-pathname x)) (name (%native-name p)) (kind (%native-file-kind name)))
    (and (/= kind 0)
         (let ((real (or (%native-realpath name) name)))
           (pathname (if (and (= kind 2) (not (and (> (length real) 0) (char= (char real (1- (length real))) #\/))))
                         (concatenate 'string real "/")
                         real))))))

(defun delete-file (x)
  (let* ((p (%fs-pathname x)) (name (%native-name p)) (kind (%native-file-kind name)))
    (when (= kind 0)
      (error 'file-error :pathname x :format-control "cannot delete ~A: no such file"
                         :format-arguments (list name)))
    (unless (= 0 (%with-c-string (c name)
                   (if (= kind 2) (%c-call "rmdir" "i(p)" c) (%c-call "unlink" "i(p)" c))))
      (error 'file-error :pathname x :format-control "cannot delete ~A (error ~D)"
                         :format-arguments (list name (%c-call "clysm_errno" "i()"))))
    (when (%streamp x) (setf (stream-open x) nil (stream-fast x) nil (stream-fast-out x) nil))
    t))

(defun rename-file (from to)
  (let* ((from-path (%fs-pathname from))
         (old-true (truename from))
         (old (%native-name from-path))
         (new-path (merge-pathnames to from-path))
         (new (%native-name new-path)))
    (when (wild-pathname-p new-path)
      (error 'file-error :pathname to :format-control "wild pathname ~A not allowed here"
                         :format-arguments (list (namestring new-path))))
    (unless (%host-rename-file old new)
      (error 'file-error :pathname from :format-control "cannot rename ~A (error ~D)"
                         :format-arguments (list old (%c-call "clysm_errno" "i()"))))
    (values new-path old-true (truename new-path))))

(defun ensure-directories-exist (p &key verbose)
  (declare (ignore verbose))
  (let* ((path (pathname p)))
    (when (wild-pathname-p path :directory)
      (error 'file-error :pathname path :format-control "wild directory in ~A"
                         :format-arguments (list (namestring path))))
    (let* ((dir (let ((p (%physical path)))
                  (concatenate 'string (%device-prefix (pathname-device p)) (directory-namestring p))))
           (existed (or (equal dir "") (/= 0 (%native-file-kind dir)))))
      (unless existed
        (unless (= 0 (%with-c-string (c dir) (%c-call "clysm_mkdirs" "i(p)" c)))
          (error 'file-error :pathname path :format-control "cannot make the directory ~A"
                             :format-arguments (list dir))))
      (values p (not existed)))))

(defun file-write-date (p)
  (let* ((path (%fs-pathname p)) (name (%native-name path))
         (s (%with-c-string (c name) (%c-call "clysm_file_mtime" "d(p)" c))))
    (and (>= s 0) (+ +unix-epoch-offset+ (floor s)))))

(defun %dir-entries (fs dir)
  "The entries of the directory DIR (a string ending in / or empty), as a list
of (name . directory-p)."
  (declare (ignore fs))
  (let* ((d (if (string= dir "") "." dir))
         (handle (%with-c-string (c d) (%c-call "opendir" "p(p)" c))))
    (unless (eql handle 0)
      (let ((r nil))
        (unwind-protect
             (loop (let ((name (%from-c-string (%c-call "clysm_readdir" "p(p)" handle))))
                     (unless name (return))
                     (push (cons name (= 2 (%native-file-kind (concatenate 'string dir name)))) r)))
          (%c-call "closedir" "i(p)" handle))
        (nreverse r)))))

(defun %delete-directory (directory)
  "Delete the empty directory DIRECTORY."
  (unless (= 0 (%with-c-string (c (%native-name (%fs-pathname directory))) (%c-call "rmdir" "i(p)" c)))
    (error 'file-error :pathname directory))
  t)

;;; ------------------------------------------------------------
;;; The process
;;; ------------------------------------------------------------

(defun %init-host-features ()
  "Add the host operating system and processor to *FEATURES* (CLHS
24.1.2.1.1), with the names of trivial-features."
  (if (%native-p)
      (let ((platform (%from-c-string (%c-call "clysm_platform" "p()"))))
        (dolist (f (cond ((string= platform "linux") '(:unix :linux))
                         ((string= platform "darwin") '(:unix :darwin :bsd))
                         ((string= platform "freebsd") '(:unix :bsd :freebsd))
                         (t '(:unix))))
          (pushnew f *features*)))
      (%js-init-host-features))
  (pushnew :little-endian *features*)
  (pushnew :64-bit *features*)
  (pushnew (%host-processor) *features*))

(defun %getenv (name)
  "The value of the environment variable NAME, or NIL."
  (if (%native-p)
      (%with-c-string (c name) (%from-c-string (%c-call "getenv" "p(p)" c)))
      (%js-getenv name)))

(defun %setenv (name value)
  "Set the environment variable NAME to VALUE (a string), or unset it when
VALUE is NIL."
  (%with-c-string (n name)
    (if value
        (%with-c-string (v value) (%c-call "setenv" "i(ppi)" n v 1))
        (%c-call "unsetenv" "i(p)" n)))
  value)

(defun %getcwd ()
  "The working directory, as a string ending in a slash."
  (let ((cwd (%from-c-string (%c-call "clysm_getcwd" "p()") t)))
    (if cwd
        (if (and (> (length cwd) 0) (char= (char cwd (1- (length cwd))) #\/)) cwd (concatenate 'string cwd "/"))
        (namestring *default-pathname-defaults*))))

(defun %chdir (directory)
  (%with-c-string (c (namestring directory)) (= 0 (%c-call "chdir" "i(p)" c))))

(defun %native-processor-name ()
  (%from-c-string (%c-call "clysm_processor" "p()")))

(defun %host-processor ()
  "The processor, a keyword of trivial-features (:X86-64, :ARM64)."
  (if (%native-p)
      (intern (string-upcase (%native-processor-name)) "KEYWORD")
      (%js-host-processor)))

(defun %native-random-seed () (%c-call "clysm_random_seed" "i()"))


;;; ------------------------------------------------------------
;;; Subprocesses (runtime/process.lisp), started by native/rt/process.c
;;; ------------------------------------------------------------

(defun %c-int32-array (values)
  (let ((v (%make-bytes (* 4 (max 1 (length values))))))
    (loop for x in values for i from 0
          do (%c-op "store" "v(pi)" (+ (%c-data v) (* 4 i)) x))
    v))

(defun %c-int32-ref (v i) (%c-op "load" "i(p)" (+ (%c-data v) (* 4 i))))

(defun %c-string-array (strings)
  "The C strings STRINGS and an array of their addresses ending in NULL:
(values array strings), both to be referred to while the array is used."
  (let* ((cs (mapcar #'%c-string strings))
         (v (%make-bytes (* 8 (1+ (length cs))))))
    (loop for c in cs for i from 0
          do (%c-op "store" "v(pL)" (+ (%c-data v) (* 8 i)) (%c-data c)))
    (%c-op "store" "v(pL)" (+ (%c-data v) (* 8 (length cs))) 0)
    (values v cs)))

;;; a process: its id, and this process's ends of its pipes (or NIL), and
;;; the octets of an unfinished character read from each
(defstruct (%native-process (:constructor %make-native-process (pid in out err)))
  pid in out err (pending-out nil) (pending-err nil))

(defvar *%native-processes* (make-hash-table))

(defun %native-environment (environment)
  (when environment
    (mapcar (lambda (e) (if (consp e) (format nil "~A=~A" (car e) (cdr e)) e)) environment)))

(defun %native-stdio (x direction)
  "(values mode fd) of the stream specifier X of a process."
  (cond ((eq x :stream) (values 2 -1))
        ((member x '(:interactive :inherit)) (values 1 -1))
        ((member x '(nil :ignore)) (values 0 -1))
        ((eq x :output) (values 4 -1))
        ((or (stringp x) (pathnamep x))
         (let ((fd (%with-c-string (c (%native-name (pathname x)))
                     (%c-call "clysm_open_for" "i(pi)" c (ecase direction (:input 0) (:output 1) (:append 2))))))
           (when (< fd 0)
             (error 'file-error :pathname x :format-control "cannot open ~A for a process"
                                :format-arguments (list (namestring x))))
           (values 3 fd)))
        (t (error "~S is not a stream specifier for a process here" x))))

(defun %native-spawn (command input output error-output directory environment
                      &key (if-output-exists :supersede) (if-error-output-exists :supersede))
  "Starts COMMAND; returns the id of its %NATIVE-PROCESS."
  (let ((argv (if (stringp command) (list "/bin/sh" "-c" command) (mapcar #'%program-argument command))))
    (multiple-value-bind (m0 f0) (%native-stdio input :input)
      (multiple-value-bind (m1 f1) (%native-stdio output (if (eq if-output-exists :append) :append :output))
        (multiple-value-bind (m2 f2) (%native-stdio error-output
                                                    (if (eq if-error-output-exists :append) :append :output))
          (multiple-value-bind (args arg-strings) (%c-string-array argv)
            (multiple-value-bind (env env-strings)
                (if environment (%c-string-array (%native-environment environment)) (values nil nil))
              (let* ((modes (%c-int32-array (list m0 m1 m2)))
                     (fds (%c-int32-array (list f0 f1 f2)))
                     (cwd (and directory (%c-string (%native-name (pathname directory)))))
                     (pid (%c-call "clysm_spawn" "l(ppppp)" (%c-data args) (if env (%c-data env) 0)
                                   (if cwd (%c-data cwd) 0) (%c-data modes) (%c-data fds))))
                (%touch (list arg-strings env-strings))
                (dolist (fd (list f0 f1 f2)) (when (>= fd 0) (%c-call "close" "i(i)" fd)))
                (when (< pid 0)
                  (error "Cannot run ~S: error ~D" command (- pid)))
                (let ((id pid))
                  (setf (gethash id *%native-processes*)
                        (%make-native-process pid (and (= m0 2) (%c-int32-ref fds 0))
                                              (and (= m1 2) (%c-int32-ref fds 1)) (and (= m2 2) (%c-int32-ref fds 2))))
                  id)))))))))

(defun %native-proc (id) (or (gethash id *%native-processes*) (error "no process ~S" id)))

(defun %native-read-octets (fd n)
  "Up to N octets read from FD (waiting for one), or NIL at its end."
  (%native-wait-input fd)
  (let* ((v (%make-bytes n)) (k (%c-call "clysm_read" "l(ipl)" fd (%c-data v) n)))
    (and (> k 0) (if (= k n) v (subseq v 0 k)))))

(defun %native-read-text (p fd n)
  (let* ((which (if (eql fd 1) :out :err))
         (pending (if (eq which :out) (%native-process-pending-out p) (%native-process-pending-err p)))
         (o (%native-read-octets (if (eq which :out) (%native-process-out p) (%native-process-err p)) n)))
    (cond ((and (null o) (null pending)) nil)
          (t (let* ((all (if pending (concatenate '(vector (unsigned-byte 8)) pending (or o #())) o))
                    (bytes (let ((b (%make-bytes (length all)))) (dotimes (i (length all) b) (%set-bytes-ref b i (aref all i)))))
                    (end (length bytes)))
               ;; (an unfinished UTF-8 sequence at the end waits for the next read)
               (when o
                 (let ((start (max 0 (- end 3))))
                   (loop for i from (1- end) downto start
                         for b = (%bytes-ref bytes i)
                         do (cond ((< b #x80) (return))
                                  ((>= b #xC0)
                                   (let ((need (cond ((>= b #xF0) 4) ((>= b #xE0) 3) (t 2))))
                                     (when (< (- end i) need) (setq end i))
                                     (return)))))))
               (let ((rest (and (< end (length bytes)) (subseq bytes end))))
                 (if (eq which :out)
                     (setf (%native-process-pending-out p) rest)
                     (setf (%native-process-pending-err p) rest)))
               (%utf8-decode bytes 0 end))))))

(defun %process-manager-call (op &rest args)
  (let ((p (%native-proc (first args))))
    (cond ((string= op "readText") (%native-read-text p (second args) (third args)))
          ((string= op "read")
           (%native-read-octets (if (eql (second args) 1) (%native-process-out p) (%native-process-err p))
                                (third args)))
          ((string= op "available")
           (let ((fd (if (eql (second args) 1) (%native-process-out p) (%native-process-err p))))
             (and fd (= 1 (%c-call "clysm_readable" "i(i)" fd)))))
          ((string= op "write")
           (let ((c (%c-string (second args))))
             (%c-call "clysm_write_all" "i(ipl)" (%native-process-in p) (%c-data c) (1- (length c)))))
          ((string= op "closeInput")
           (when (%native-process-in p)
             (%c-call "close" "i(i)" (%native-process-in p))
             (setf (%native-process-in p) nil)))
          ((string= op "pid") (%native-process-pid p))
          ((string= op "kill") (%c-call "kill" "i(li)" (%native-process-pid p) (if (equal (second args) "SIGKILL") 9 15)))
          (t (error "no process operation ~A" op)))))

(defun %process-fill (s)
  "Read the next chunk of the process output into the buffer of S; false at its end."
  (with-slots (process fd buffer index eof) s
    (if eof
        nil
        (let ((chunk (if (typep s '%process-input)
                         (%process-manager-call "readText" (%process-id process) fd 65536)
                         (%process-manager-call "read" (%process-id process) fd 65536))))
          (if (null chunk)
              (progn (setf eof t) nil)
              (progn (setf buffer chunk index 0) t))))))

(defun %native-finish (process code signal)
  (setf (%process-exit-code process) code
        (%process-signal process) (and signal (/= signal 0) signal))
  (let ((p (gethash (%process-id process) *%native-processes*)))
    (when p
      (dolist (fd (list (%native-process-in p) (%native-process-out p) (%native-process-err p)))
        (when fd (%c-call "close" "i(i)" fd)))
      (remhash (%process-id process) *%native-processes*))))

(defun %process-wait (process)
  "Wait until PROCESS exits; return its exit code (128 plus the number of the
signal that ended it) and the signal number or NIL."
  (unless (%process-exit-code process)
    (let* ((sig (%c-int32-array '(0)))
           (code (%c-call "clysm_wait" "i(lip)" (%native-process-pid (%native-proc (%process-id process))) 1
                          (%c-data sig))))
      (%native-finish process code (%c-int32-ref sig 0))))
  (values (%process-exit-code process) (%process-signal process)))

(defun %process-status (process)
  "The exit code of PROCESS, or NIL while it runs."
  (or (%process-exit-code process)
      (let* ((sig (%c-int32-array '(0)))
             (code (%c-call "clysm_wait" "i(lip)" (%native-process-pid (%native-proc (%process-id process))) 0
                            (%c-data sig))))
        (and (>= code 0) (progn (%native-finish process code (%c-int32-ref sig 0)) code)))))

(defun %process-pid (process) (%process-manager-call "pid" (%process-id process)))

(defun %process-kill (process &optional urgent)
  (%process-manager-call "kill" (%process-id process) (if urgent "SIGKILL" "SIGTERM"))
  t)

(defun %launch-program (command &key input output error-output directory environment
                                     (element-type 'character) (if-output-exists :supersede)
                                     (if-error-output-exists :supersede))
  "Start COMMAND (a string for the shell, or a list of the program and its
arguments) without waiting.  INPUT, OUTPUT and ERROR-OUTPUT are :STREAM (a
Lisp stream), :INTERACTIVE, NIL or a file; ERROR-OUTPUT may be :OUTPUT.
Returns the process and its input, output and error output streams (or NIL)."
  (let* ((id (%native-spawn command input output error-output directory environment
                            :if-output-exists if-output-exists :if-error-output-exists if-error-output-exists))
         (process (%make-process id command))
         (binary (not (subtypep element-type 'character)))
         (input-class (if binary '%process-binary-input '%process-input)))
    (values process
            (and (eq input :stream) (make-instance '%process-output :process process))
            (and (eq output :stream) (make-instance input-class :process process :fd 1))
            (and (eq error-output :stream) (make-instance input-class :process process :fd 2)))))

(defun %run-program-sync (command &key input directory environment (output :pipe) (error-output :pipe))
  "Run COMMAND (a string for the shell, or a list of the program and its
arguments) and wait until it exits.  INPUT is a string given to its standard
input, :INTERACTIVE (this process's) or NIL (none).  OUTPUT and
ERROR-OUTPUT are :PIPE (returned as strings), :INTERACTIVE or NIL.
Returns the output, the error output and the exit code (128 plus the signal
number if a signal ended it)."
  (multiple-value-bind (process in out err)
      (%launch-program command :input (cond ((stringp input) :stream) ((eq input :interactive) :interactive))
                               :output (if (eq output :pipe) :stream (if (eq output :interactive) :interactive nil))
                               :error-output (if (eq error-output :pipe) :stream
                                                 (if (eq error-output :interactive) :interactive nil))
                               :directory directory :environment environment)
    (when in
      (write-string input in)
      (close in))
    ;; (the error output read as it comes, after the output: a child that
    ;; fills the pipe of its error output first waits for it)
    (flet ((slurp (s)
             (and s (with-output-to-string (o)
                      (loop for c = (read-char s nil nil) while c do (write-char c o))))))
      (let* ((stdout (slurp out)) (stderr (slurp err)))
        (values (or stdout (and (eq output :pipe) "")) (or stderr (and (eq error-output :pipe) ""))
                (%process-wait process))))))


;;; ------------------------------------------------------------
;;; Tracked instances (runtime/js.lisp has the version of JavaScript, with
;;; weak references): here the instances are held by a table of the class,
;;; so tracking keeps them alive (it is meant for development)
;;; ------------------------------------------------------------

(defun track-instances (&optional (on t))
  "While ON, the instances made by ALLOCATE-INSTANCE are tracked: when a class
is redefined with different slots, its living instances get the new slots
and UPDATE-INSTANCE-FOR-REDEFINED-CLASS is called for them."
  (if on
      (let ((table (make-hash-table :test 'eq)))
        (setq *track-instance-hook* (lambda (class instance) (push instance (gethash class table)))
              *live-instances-updater* #'%update-obsolete-instances
              *live-instances-hook* (lambda (class) (reverse (gethash class table)))))
      (setq *track-instance-hook* nil))
  on)



;;; ------------------------------------------------------------
;;; Sockets (runtime/stream.lisp: socket streams; native/rt/net.c): a
;;; connection is its file descriptor
;;; ------------------------------------------------------------

(defun %net-error () (%from-c-string (%c-call "clysm_net_error" "p()")))

(defvar *tcp-connect-timeout* 30
  "Seconds that %TCP-CONNECT tries an address of the host before the next.")

(defun %tcp-connect (host port &key (timeout *tcp-connect-timeout*))
  "Open a TCP connection to HOST (a string) and PORT; returns a connection id.
Each address of HOST is tried for TIMEOUT seconds; the other threads run
meanwhile."
  (let ((addresses (%with-c-string (c (string host))
                     (%c-call "clysm_tcp_addresses" "L(pi)" c port))))
    (when (eql addresses 0)
      (error 'simple-error :format-control "cannot connect to ~A:~D: ~A"
                           :format-arguments (list host port (%net-error))))
    (unwind-protect
         (let ((reason nil))
           (do ((a addresses (%c-call "clysm_tcp_address_next" "L(L)" a)))
               ((eql a 0)
                (error 'simple-error :format-control "cannot connect to ~A:~D: ~A"
                                     :format-arguments (list host port reason)))
             (let ((fd (%c-call "clysm_tcp_connect_start" "i(L)" a)))
               (if (< fd 0)
                   (setq reason (%net-error))
                   (if (%native-wait-fd (- -1 fd) timeout t)
                       (if (eql 0 (%c-call "clysm_tcp_connect_finish" "i(i)" fd))
                           (return fd)
                           (setq reason (%net-error)))
                       (progn (%c-call "close" "i(i)" fd)
                              (setq reason "timed out")))))))
      (%c-call "clysm_tcp_addresses_free" "v(L)" addresses))))

(defun %local-connect (path)
  "Open a connection to the Unix domain socket PATH; returns a connection id."
  (let ((fd (%with-c-string (c (namestring path)) (%c-call "clysm_local_connect" "i(p)" c))))
    (when (< fd 0)
      (error 'simple-error :format-control "cannot connect to ~A: ~A"
                           :format-arguments (list path (%net-error))))
    fd))

(defun %tcp-write (id octets &key (start 0) end)
  "Write the octets of the vector OCTETS (from START to END) to connection ID."
  (let* ((end (or end (length octets)))
         (n (- end start))
         (v (if (and (%bytes-p octets) (= start 0))
                octets
                (let ((b (%make-bytes n)))
                  (dotimes (i n b) (%set-bytes-ref b i (aref octets (+ start i))))))))
    (unless (= 0 (%c-call "clysm_write_all" "i(ipl)" id (%c-data v) n))
      (error 'simple-error :format-control "cannot write to the connection ~D (error ~D)"
                           :format-arguments (list id (%c-call "clysm_errno" "i()"))))
    octets))

(defun %tcp-read (id buffer &key (start 0) end)
  "Read available octets from connection ID into BUFFER (blocking until at
least one arrives); returns the index after the last octet stored, which is
START at end of file."
  (let* ((end (or end (length buffer)))
         (n (- end start))
         (direct (and (%bytes-p buffer) (= start 0)))
         (v (if direct buffer (%make-bytes n)))
         (k (progn (%native-wait-input id)
                   (%c-call "clysm_read" "l(ipl)" id (%c-data v) n))))
    (when (< k 0)
      (error 'simple-error :format-control "cannot read from the connection ~D (error ~D)"
                           :format-arguments (list id (%c-call "clysm_errno" "i()"))))
    (unless direct
      (dotimes (i k) (setf (aref buffer (+ start i)) (%bytes-ref v i))))
    (+ start k)))

(defun %tcp-available-p (id)
  "True when a read of connection ID would not wait."
  (= 1 (%c-call "clysm_readable" "i(i)" id)))

(defun %tcp-listen (host port)
  "Listen for TCP connections on HOST (a string, or NIL for all interfaces)
and PORT (0 for any free port); returns the server id and the port."
  (let* ((out (%c-int32-array '(0)))
         (fd (if host
                 (%with-c-string (c (string host)) (%c-call "clysm_tcp_listen" "i(pip)" c port (%c-data out)))
                 (%c-call "clysm_tcp_listen" "i(pip)" 0 port (%c-data out)))))
    (when (< fd 0)
      (error 'simple-error :format-control "cannot listen on ~A:~D: ~A"
                           :format-arguments (list (or host "*") port (%net-error))))
    (values fd (%c-int32-ref out 0))))

(defun %tcp-accept (server)
  "Wait for a connection to the server SERVER; returns a connection id."
  (let ((fd (progn (%native-wait-input server) (%c-call "clysm_tcp_accept" "i(i)" server))))
    (when (< fd 0) (error "cannot accept a connection: ~A" (%net-error)))
    fd))

(defun %tcp-data-seq ()
  "A number that changes when data arrives on any connection."
  0)

(defun %tcp-close-server (server) (%c-call "close" "i(i)" server) t)
(defun %tcp-close (id) (%c-call "close" "i(i)" id) t)


;;; ------------------------------------------------------------
;;; Green threads (runtime/thread.lisp has the rest; docs/NATIVE.md
;;; "Threads"): each thread runs on a C stack of its own (native/rt/coro.c)
;;; and has its own dynamic binding stack.  One runs until it waits (a lock, a condition
;;; variable, another thread, SLEEP, THREAD-YIELD, input from a socket, a
;;; pipe or the terminal) or its time slice is over at an interrupt check;
;;; then the scheduler switches to the next that can run, or waits (poll)
;;; until one can.
;;; ------------------------------------------------------------

;;; (THREAD-NATIVE of a thread: its stack, its binding stack and depth while
;;; it does not run, when its wait is over, whether it was woken, and the
;;; file descriptor whose input it waits for)
(defstruct (%nthread (:constructor %make-nthread (handle bstack bsp)))
  handle bstack bsp (deadline nil) (woken nil) (fd nil))

(defvar *%run-queue* nil "The threads that can run and wait for their turn, in order.")
(defvar *%dead-stacks* nil "The stacks of threads that ended, freed by the next switch.")
(defun %thread-stack-megabytes ()
  "The environment variable CLYSM_THREAD_STACK_MB, or 256."
  (let ((v (ignore-errors (parse-integer (or (%getenv "CLYSM_THREAD_STACK_MB") "")))))
    (or v 256)))
(defparameter *thread-stack-megabytes* (when (%native-p) (%thread-stack-megabytes))
  "The size of the stack of a thread (reserved: its pages are made as it
grows).  NIL on Node.js, when a module is built (src/preinit.lisp):
%NATIVE-INIT-HOST then sets it when the program starts, unless a file run
when compiling (--preinit-through) has set it.")

(defun %threads-supported-p () t)

(defun %can-wait-p ()
  "True if the current thread can wait letting the others run."
  (and *threads-started* t))

(defun %nthread-of (th)
  (or (thread-native th)
      ;; (the program's own thread: its stack is the program's)
      (setf (thread-native th)
            (%make-nthread (%c-call "clysm_coro_current" "L()") nil 0))))

(defun %switch-to (th)
  "Run the thread TH (not the current one) until another switches back."
  (let* ((self (current-thread))
         (from (%nthread-of self))
         (to (%nthread-of th)))
    (unless (eq self th)
      (setf (%nthread-bstack from) (%bstack) (%nthread-bsp from) (%bsp))
      (%c-call "clysm_coro_switch_bindings" "v(LoI)" (%nthread-handle to)
               (%nthread-bstack to) (%nthread-bsp to))
      ;; Back on the original stack, with its bindings installed.
      (loop while *%dead-stacks*
            do (%c-call "clysm_coro_free" "v(L)" (pop *%dead-stacks*)))
      (%resumed))))

(defun %runnable-waiters (block)
  "Make the waiting threads whose wait is over runnable: their time passed,
their input came.  BLOCK: wait (poll) until there is one; false if there is
none to wait for."
  (let ((now (get-internal-real-time)) (earliest nil) (fds nil) (found nil))
    (dolist (th *all-threads*)
      (let ((n (thread-native th)))
        (when (and n (eq (thread-state th) :waiting) (thread-wake th)
                   (not (member th *%run-queue*)))
          (let ((deadline (%nthread-deadline n)) (fd (%nthread-fd n)))
            (cond ((and deadline (<= deadline now))
                   (setf (thread-wake th) nil)
                   (setq *%run-queue* (append *%run-queue* (list th)) found t))
                  ((and fd (= 1 (%c-call "clysm_fd_ready" "i(i)" fd)))
                   (setf (thread-wake th) nil (%nthread-woken n) t)
                   (setq *%run-queue* (append *%run-queue* (list th)) found t))
                  (t (when (and deadline (or (null earliest) (< deadline earliest))) (setq earliest deadline))
                     (when fd (push fd fds))))))))
    (cond (found t)
          ((not block) nil)
          ((and (null earliest) (null fds)) nil)
          (t (let ((v (%c-int32-array fds)))
               (%c-call "clysm_poll_fds" "v(pii)" (%c-data v) (length fds)
                        (if earliest (max 0 (- earliest now)) -1)))
             (%runnable-waiters nil)
             t))))

(defun %schedule ()
  "The current thread waits or yields: run the next thread that can run
(this one, when it is the next)."
  (loop
    (let ((next (pop *%run-queue*)))
      (cond ((null next)
             (unless (%runnable-waiters t)
               (error "~S waits for ever: every thread waits for another" (current-thread))))
            ((thread-alive-p next)
             (return (%switch-to next)))))))

(defun %wait (&optional timeout what)
  "Wait until another thread ends the wait (%WAKE) or, with TIMEOUT
(seconds), until it is over: :WOKEN or :TIMEOUT.  The thread's interrupts
run first."
  (let* ((th (current-thread)) (n (%nthread-of th)))
    (%run-interrupts th)
    (setf (thread-wake th) t
          (thread-state th) :waiting
          (thread-waiting-for th) what
          (%nthread-woken n) nil
          (%nthread-deadline n) (and timeout (+ (get-internal-real-time)
                                                (max 0 (round (* timeout +ms-per-second+))))))
    (unwind-protect (%schedule)
      (setf (thread-wake th) nil
            (thread-state th) :running
            (thread-waiting-for th) nil
            (%nthread-deadline n) nil
            (%nthread-fd n) nil))
    (%run-interrupts th)
    (if (%nthread-woken n) :woken :timeout)))

(defun %wake (thread)
  (when (thread-wake thread)
    (setf (thread-wake thread) nil)
    (setf (%nthread-woken (%nthread-of thread)) t)
    (incf *wakeups*)
    (setq *%run-queue* (append *%run-queue* (list thread)))))

(defun %native-wait-input (fd &optional timeout)
  "Wait, letting the other threads run (with threads), until FD can be read
or TIMEOUT seconds passed: false if the time was over.  (Without threads it
does not wait: the read that follows does.)"
  (%native-wait-fd fd timeout (not (%can-wait-p))))

(defun %native-wait-fd (code timeout block)
  "Wait until CODE is ready: a file descriptor (>= 0) that can be read, or
-1-fd for one that can be written, or TIMEOUT seconds (NIL: no limit)
passed: false if the time was over.  With threads the others run meanwhile;
else BLOCK: wait (poll), or return true at once."
  (let ((deadline (and timeout (+ (get-internal-real-time)
                                  (round (* timeout +ms-per-second+))))))
    (loop
      (when (= 1 (%c-call "clysm_fd_ready" "i(i)" code)) (return t))
      (let ((left (and deadline (- deadline (get-internal-real-time)))))
        (when (and left (<= left 0)) (return nil))
        (cond ((%can-wait-p)
               (setf (%nthread-fd (%nthread-of (current-thread))) code)
               (incf *io-waiters*)
               (unwind-protect (%wait (and left (/ left +ms-per-second+)) :input)
                 (decf *io-waiters*)))
              ((not block) (return t))
              (t (let ((v (%c-int32-array (list code))))
                   (%c-call "clysm_poll_fds" "v(pii)" (%c-data v) 1 (if left (max 0 left) -1)))))))))

(defvar *signal-fd* nil
  "NIL, or the descriptor that has an octet for each caught signal that came.")

(defun catch-signals (&rest numbers)
  "Catch the signals NUMBERS (15: SIGTERM, 2: SIGINT) from now on: they no
longer end the program, and WAIT-SIGNAL returns them.  Returns the file
descriptor that can be read when one came, for a program that waits with
poll itself.  The programs it starts have the signals as the system does."
  (dolist (number numbers)
    (let ((fd (%c-call "clysm_catch_signal" "i(i)" number)))
      (when (< fd 0)
        (error "cannot catch the signal ~D (error ~D)" number (%c-call "clysm_errno" "i()")))
      (setq *signal-fd* fd)))
  *signal-fd*)

(defun wait-signal (&key timeout)
  "Wait, letting the other threads run, until a signal of CATCH-SIGNALS
comes, at most TIMEOUT seconds (NIL: no limit); its number, or NIL if the
time was over.  One thread waits at a time."
  (unless *signal-fd* (error "no signal is caught (~S)" 'catch-signals))
  (when (%native-wait-fd *signal-fd* timeout t)
    (let ((number (%c-call "clysm_take_signal" "i()")))
      (and (> number 0) number))))

(defun %fd-wait-input ()
  "With threads, wait for input from the terminal letting the others run."
  (%native-wait-input 0))

(defun thread-yield ()
  "Let the other threads that can run, run."
  (when (and (%can-wait-p) (or *%run-queue* (%runnable-waiters nil)))
    (let ((th (current-thread)))
      (setq *%run-queue* (append *%run-queue* (list th)))
      (%schedule)
      (%run-interrupts th)))
  nil)

(defun %thread-poll ()
  (when *threads-started*
    (%set-poll-count *poll-interval*)
    (let ((th (current-thread)))
      (when (thread-interrupts th)
        (%run-interrupts th))
      ;; preemption: its time slice is over and another thread may run
      (when (and (not *preemption-inhibited*) (cdr *all-threads*)
                 (>= (- (get-internal-real-time) *slice-start*) *time-slice*))
        (thread-yield)))))

;;; OS threads. Each worker has fresh dynamic state and calls a compiled
;;; thunk. Its creator owns the handle and consumes its result with JOIN.
(defstruct (%os-thread (:constructor %make-os-thread (name)))
  name handle result failure)
(defvar *os-worker* nil)

(defun make-os-thread (function &key name)
  (let* ((thread (%make-os-thread name))
         (handle
           (%c-call "clysm_os_start" "L(o)"
                    (lambda ()
                      (let ((*os-worker* t) (*threads-started* nil)
                            (*handler-frames* (%make-handler-frames 8 nil)) (*handler-clusters* 0)
                            (*restart-frames* (%make-restart-frames 8 nil)) (*restart-clusters* 0)
                            (*condition-restarts* nil) (*debug-frame-stack* nil)
                            (*interrupt-poll-function* nil))
                        (handler-case (setf (%os-thread-result thread) (funcall function))
                          (error (e) (setf (%os-thread-failure thread) e))))))))
    (when (zerop handle) (error "Cannot start OS thread ~S" name))
    (setf (%os-thread-handle thread) handle)
    thread))

(defun join-os-thread (thread)
  (unless (zerop (%c-call "clysm_os_join" "i(L)" (%os-thread-handle thread)))
    (error "Cannot join OS thread ~S" (%os-thread-name thread)))
  (when (%os-thread-failure thread) (error (%os-thread-failure thread)))
  (%os-thread-result thread))

(defun make-os-mutex ()
  (let ((m (%c-call "clysm_mutex_new" "p()")))
    (if (zerop m) (error "Cannot allocate mutex") m)))
(defun os-mutex-lock (m)
  (unless (zerop (%c-call "pthread_mutex_lock" "i(p)" m)) (error "Mutex lock failed")))
(defun os-mutex-unlock (m)
  (unless (zerop (%c-call "pthread_mutex_unlock" "i(p)" m)) (error "Mutex unlock failed")))
(defmacro with-os-mutex ((mutex) &body body)
  (let ((m (gensym)))
    `(let ((,m ,mutex))
       (let ((*preemption-inhibited* t))
         (os-mutex-lock ,m)
         (unwind-protect (progn ,@body) (os-mutex-unlock ,m))))))
(defun destroy-os-mutex (m)
  (unless (zerop (%c-call "pthread_mutex_destroy" "i(p)" m)) (error "Mutex still in use"))
  (%c-call "free" "v(p)" m))

(defun make-os-condition ()
  (let ((c (%c-call "clysm_condition_new" "p()")))
    (if (zerop c) (error "Cannot allocate condition variable") c)))
(defun os-condition-wait (condition mutex)
  (unless (zerop (%c-call "pthread_cond_wait" "i(pp)" condition mutex)) (error "Condition wait failed")))
(defun os-condition-notify (condition &optional broadcast)
  (unless (zerop (if broadcast (%c-call "pthread_cond_broadcast" "i(p)" condition)
                     (%c-call "pthread_cond_signal" "i(p)" condition)))
    (error "Condition notification failed")))
(defun destroy-os-condition (condition)
  (unless (zerop (%c-call "pthread_cond_destroy" "i(p)" condition)) (error "Condition still in use"))
  (%c-call "free" "v(p)" condition))

(defstruct (%mailbox (:constructor %make-mailbox (mutex reader writer)))
  mutex reader writer head tail)

(defun make-mailbox ()
  (let ((fds (%c-int32-array '(0 0))) (m (make-os-mutex)))
    (unless (zerop (%c-call "clysm_mail_pipe" "i(p)" (%c-data fds)))
      (destroy-os-mutex m)
      (error "Cannot create mailbox pipe"))
    (%make-mailbox m (%c-int32-ref fds 0) (%c-int32-ref fds 1))))

(defun mailbox-fd (box) (%mailbox-reader box))

(defun mailbox-send (box message)
  (let ((cell (list message)))
    (with-os-mutex ((%mailbox-mutex box))
      (if (%mailbox-tail box)
          (setf (cdr (%mailbox-tail box)) cell)
          (progn
            (unless (zerop (%c-call "clysm_mail_byte" "i(ii)" (%mailbox-writer box) 1))
              (error "Cannot wake mailbox reader"))
            (setf (%mailbox-head box) cell)))
      (setf (%mailbox-tail box) cell)))
  message)

(defun mailbox-receive (box &key (wait t))
  (loop
    (with-os-mutex ((%mailbox-mutex box))
      (let ((head (%mailbox-head box)))
        (when head
          (unless (cdr head)
            (unless (zerop (%c-call "clysm_mail_byte" "i(ii)" (mailbox-fd box) 0))
              (error "Cannot clear mailbox notification"))
            (setf (%mailbox-tail box) nil))
          (setf (%mailbox-head box) (cdr head))
          (return-from mailbox-receive (values (car head) t)))))
    (unless wait (return (values nil nil)))
    (%native-wait-fd (mailbox-fd box) nil t)))

(defun close-mailbox (box)
  (%c-call "close" "i(i)" (%mailbox-reader box))
  (%c-call "close" "i(i)" (%mailbox-writer box))
  (destroy-os-mutex (%mailbox-mutex box)))


(defun make-thread (function &key name)
  "Start a thread that calls FUNCTION; it runs when the current thread waits."
  (when *os-worker* (error "Green threads run on the main OS thread"))
  (%main-thread)
  (%nthread-of (%main-thread))
  (let* ((th (%make-thread name function))
         (handle (%c-call "clysm_coro_new" "L(L)" (* *thread-stack-megabytes* 1024 1024))))
    (when (eql handle 0) (error "cannot make the stack of a thread"))
    (setf (thread-native th) (%make-nthread handle (make-array 64) 0))
    (%register-c-callback
     handle
     (lambda (frame)
       (declare (ignore frame))
       ;; nothing of the dynamic environment of the thread that made it
       (let ((*current-thread* th)
             (*handler-frames* (%make-handler-frames 8 nil))
             (*handler-clusters* 0)
             (*restart-frames* (%make-restart-frames 8 nil))
             (*restart-clusters* 0)
             (*condition-restarts* nil)
             (*debug-frame-stack* nil))
         (setf (thread-state th) :running)
         (%resumed)
         (%run-thread th)
         ;; it ended: its stack is freed from another, which runs now (as
         ;; this thread: *CURRENT-THREAD* is still bound)
         (remhash handle *%c-callbacks*)
         (push handle *%dead-stacks*)
         (loop (%schedule)))))
    (push th *all-threads*)
    (setq *threads-started* t)
    ;; the thread that made it goes on first
    (setq *%run-queue* (append *%run-queue* (list th)))
    th))

(defun %call-as-main-thread (function)
  (multiple-value-prog1 (funcall function) (%main-done)))

(defun %main-done () nil)

(defun %native-init-host ()
  "Set what a native program has from its start: its arguments, the host's
features, the stack size of its threads, and, as SBCL's, the working
directory as *DEFAULT-PATHNAME-DEFAULTS*.  Nothing on Node.js, where
src/preinit.lisp runs the runtime's toplevel forms without the C library:
%IMAGE-START calls it in a program started from that heap.  A file whose
toplevel forms ran when compiling (--preinit-through) may have set the stack
size, which stays; the arguments and the working directory are those of the
start."
  (when (%native-p)
    (setq *posix-argv* (%command-line-arguments))
    (%init-host-features)
    (unless *thread-stack-megabytes*
      (setq *thread-stack-megabytes* (%thread-stack-megabytes)))
    (setq *default-pathname-defaults* (pathname (%getcwd)))))
(%native-init-host)

)
