# The desktop backend

*Generated from `ui/desktop.lisp` by `tools/ui-doc.py`; do not edit.*

<a id="desktop-backend"></a>
### desktop-backend

*Class*

Superclasses: [`dom-backend`](dom.md#dom-backend)

The backend of a page in the desktop application (ui/electron): the
DOM backend with a native menu bar, native dialogs and files.  Loading
desktop.lisp makes it `*backend*` when the program runs there.
