# Dialogs, files and the clipboard

*Generated from `ui/dialog.lisp` by `tools/ui-doc.py`; do not edit.*

**Contents**

- [`*ok-label*`](#xok-labelx), [`*yes-label*`](#xyes-labelx), [`*no-label*`](#xno-labelx), [`display-dialog`](#display-dialog), [`exit-dialog`](#exit-dialog), [`abort-dialog`](#abort-dialog), [`display-message`](#display-message), [`prompt-for-confirmation`](#prompt-for-confirmation), [`prompt-for-string`](#prompt-for-string), [`prompt-for-number`](#prompt-for-number), [`prompt-with-list`](#prompt-with-list), [`prompt-for-values`](#prompt-for-values), [`prompt-for-color`](#prompt-for-color), [`popup-confirmer`](#popup-confirmer), [`prompt-for-file`](#prompt-for-file), [`choose-file-to-open`](#choose-file-to-open), [`choose-file-to-save`](#choose-file-to-save), [`choose-directory`](#choose-directory), [`prompt-for-file-name`](#prompt-for-file-name), [`desktop-file-error`](#desktop-file-error), [`read-file`](#read-file), [`write-file`](#write-file), [`user-data-file`](#user-data-file), [`add-recent-document`](#add-recent-document), [`message-box`](#message-box), [`set-clipboard`](#set-clipboard), [`clipboard`](#clipboard), [`*paste-prompt*`](#xpaste-promptx)
- The command palette: every command by its name (as in the interactor: [`*command-palette-prompt*`](#xcommand-palette-promptx), [`command-palette`](#command-palette)

<a id="xok-labelx"></a>
### *ok-label*

*Variable*

Initial value: `"OK"`

The label of the button that answers a dialog.


<a id="xyes-labelx"></a>
### *yes-label*

*Variable*

Initial value: `"Yes"`

The label of the button that says yes.


<a id="xno-labelx"></a>
### *no-label*

*Variable*

Initial value: `"No"`

The label of the button that says no.


<a id="display-dialog"></a>
### display-dialog

*Function*

```lisp
(display-dialog interface &key continuation (modal t))
```

Show `interface` as a dialog.  When it is answered with `exit-dialog`,
`continuation` is called with the value and T; when it is cancelled
(`abort-dialog`, the Escape key), with `nil` and `nil`.  With `modal` false it is a
window above the application, which can be used meanwhile, with a button
that closes it (`quit-interface` does too).


<a id="exit-dialog"></a>
### exit-dialog

*Function*

```lisp
(exit-dialog value &optional (dialog (top-dialog)))
```

Answer the dialog (the topmost one) with `value`.


<a id="abort-dialog"></a>
### abort-dialog

*Function*

```lisp
(abort-dialog &optional (dialog (top-dialog)))
```

Cancel the dialog (the topmost one).


<a id="display-message"></a>
### display-message

*Function*

```lisp
(display-message control &rest arguments)
```

Show the message made by `format` from `control` and `arguments` until the user closes it.


<a id="prompt-for-confirmation"></a>
### prompt-for-confirmation

*Function*

```lisp
(prompt-for-confirmation message &key continuation title)
```

Ask the yes-or-no question `message`; `continuation` is called with the
answer (true or false) and T, or with `nil` and `nil` if the dialog was cancelled.


<a id="prompt-for-string"></a>
### prompt-for-string

*Function*

```lisp
(prompt-for-string message &key (text "") continuation title placeholder (ok-check (constantly t)))
```

Ask for a string, initially `text`; `continuation` is called with it and T, or
with `nil` and `nil`.  The dialog can be answered while `ok-check`, a function of
the string, returns true.


<a id="prompt-for-number"></a>
### prompt-for-number

*Function*

```lisp
(prompt-for-number message &key (value nil) continuation title (integer nil))
```

Ask for a number (an integer if `integer` is true), like `prompt-for-string`.


<a id="prompt-with-list"></a>
### prompt-with-list

*Function*

```lisp
(prompt-with-list items message &key continuation title print-function (selected-item (first items)))
```

Ask for one of `items`; `continuation` is called with it and T, or with `nil` and `nil`.


<a id="prompt-for-values"></a>
### prompt-for-values

*Function*

```lisp
(prompt-for-values fields &key continuation title message)
```

Ask for several values in one dialog.  `fields` is a list of
(label type &key default), `type` being `string`, `integer`, `number`, `boolean` or
(`member` ...).  `continuation` is called with the list of the values and T, or
with `nil` and `nil`; the dialog can be answered when every value is one of its type.


<a id="prompt-for-color"></a>
### prompt-for-color

*Function*

```lisp
(prompt-for-color message &key (color "#000000") continuation title)
```

Ask for a colour (like "#3366cc"); `continuation` is called with it and T, or with `nil` and `nil`.


<a id="popup-confirmer"></a>
### popup-confirmer

*Function*

```lisp
(popup-confirmer pane message &key title continuation (value-function #'identity) (ok-check (constantly t)))
```

Show `pane` in a dialog with the buttons OK and Cancel.  `continuation` is
called with what `value-function` returns for the pane and T, or with `nil` and
`nil`; OK is enabled while `ok-check`, a function of that value, returns true.


<a id="prompt-for-file"></a>
### prompt-for-file

*Function*

```lisp
(prompt-for-file &key continuation accept)
```

Let the user choose a file to read (`accept`: the kinds of files, like
".json,.txt"); `continuation` is called with its name and its text, or with
`nil` and `nil`.


<a id="choose-file-to-open"></a>
### choose-file-to-open

*Function*

```lisp
(choose-file-to-open &key continuation title filters directory many)
```

Let the user choose a file to open, in `directory`; `filters` is a list of
(name extension...).  `continuation` is called with its path, or `nil` (with
`many`, a list of paths).  Where the backend waits for the answer (the
desktop application), it is also returned; otherwise `nil` is returned and the
answer comes later (Clairn's dialogs of the system).


<a id="choose-file-to-save"></a>
### choose-file-to-save

*Function*

```lisp
(choose-file-to-save &key continuation title filters directory default-name)
```

Let the user choose a file name to save to (`default-name` at first);
`continuation` is called with the path, or `nil`.  Returned as by `choose-file-to-open`.


<a id="choose-directory"></a>
### choose-directory

*Function*

```lisp
(choose-directory &key continuation title directory)
```

Let the user choose a directory (folder); `continuation` is called with its
path, or `nil`.  Returned as by `choose-file-to-open`.


<a id="prompt-for-file-name"></a>
### prompt-for-file-name

*Function*

```lisp
(prompt-for-file-name &key continuation (operation :open) title directory default-name many)
```

Ask for the path of a file in a dialog of the application where the user
types it (`directory` and `default-name` at first): what `choose-file-name` does
where the backend has no dialog of the system.  `operation` and `continuation`
as for `choose-file-name`.


<a id="desktop-file-error"></a>
### desktop-file-error

*Condition*

Superclasses: `error`

Signalled by `write-file` when a file cannot be written.

| Slot | Initargs | Default | Accessors | Description |
|---|---|---|---|---|
| path | `:path` |  | [`desktop-file-error-path`](#desktop-file-error) | the file |
| message | `:message` |  | [`desktop-file-error-message`](#desktop-file-error) | why it could not be written |


<a id="read-file"></a>
### read-file

*Function*

```lisp
(read-file path)
```

The contents of the text file `path`, or `nil` if it cannot be read.


<a id="write-file"></a>
### write-file

*Function*

```lisp
(write-file path text)
```

Write `text` to the file `path`; signal `desktop-file-error` if that fails.
Return `path`.


<a id="user-data-file"></a>
### user-data-file

*Function*

```lisp
(user-data-file name)
```

The path of the file `name` in the directory for the application's own data
(for `read-file` and `write-file`): in the desktop application Electron's
directory (CLYSM_USER_DATA in its place), natively (Clairn) the data
directory of the application; elsewhere a name among the files kept for
this run.


<a id="add-recent-document"></a>
### add-recent-document

*Function*

```lisp
(add-recent-document path)
```

Add the file `path` to the recent documents of the system (the menu of the
application in the dock or the task bar, the recent files of the file
dialogs).  Where there is no such list it does nothing.


<a id="message-box"></a>
### message-box

*Function*

```lisp
(message-box message &key detail (buttons (list *ok-label*)) (type "info") (cancel (1- (length buttons))))
```

Show `message` (and `detail`) with `buttons`; return the index of the chosen
button (`cancel`, by default the last, if the box is closed).  `type` is
"info", "warning", "error" or "question".  The message box is the
system's where the backend has one (`backend-message-box`), else a dialog of
the page, waited for where the program can wait (`can-wait-p`); elsewhere the
dialog is shown and `message-box` returns `cancel` at once.


<a id="set-clipboard"></a>
### set-clipboard

*Function*

```lisp
(set-clipboard text)
```

Put the string `text` on the clipboard.


<a id="clipboard"></a>
### clipboard

*Function*

```lisp
(clipboard continuation)
```

Call `continuation` with the text on the clipboard.  Where the browser does
not let a page read the clipboard, the user is asked to paste it into a
dialog (and `continuation` gets `nil` if that is cancelled).


<a id="xpaste-promptx"></a>
### *paste-prompt*

*Variable*

Initial value: `"Paste the text here (Ctrl+V), then press OK"`

What the dialog says that asks the user to paste the clipboard.


## The command palette: every command by its name (as in the interactor

<a id="xcommand-palette-promptx"></a>
### *command-palette-prompt*

*Variable*

Initial value: `"Type the name of a command"`

The placeholder of the field of the command palette.


<a id="command-palette"></a>
### command-palette

*Command*

```lisp
(command-palette)
```

Show a dialog in which a command is chosen by typing part of its label;
Enter (or a double click) invokes it, which asks for its arguments.

Options: `:label "Command palette…" :key "CmdOrCtrl+Shift+P"`
