# The desktop backend

*Generated from `ui/desktop.lisp` by `tools/ui-doc.py`; do not edit.*

<a id="desktop-backend"></a>
### desktop-backend

*Class*

Superclasses: [`dom-backend`](dom.md#dom-backend)

The backend of a page in the desktop application (ui/electron): the
DOM backend with a native menu bar, native dialogs and files.  Loading
desktop.lisp makes it `*backend*` when the program runs there.


<a id="user-data-file"></a>
### user-data-file

*Function*

```lisp
(user-data-file name)
```

The path of the file `name` in the directory for the application's own data.


<a id="add-recent-document"></a>
### add-recent-document

*Function*

```lisp
(add-recent-document path)
```

Add the file `path` to the recent documents of the system (the menu of the
application in the dock or the task bar).


<a id="message-box"></a>
### message-box

*Function*

```lisp
(message-box message &key detail (buttons '("OK")) (type "info") (cancel (1- (length buttons))))
```

Show `message` (and `detail`) with `buttons`; return the index of the chosen
button (`cancel`, by default the last, if the box is closed).  `type` is
"info", "warning", "error" or "question".
