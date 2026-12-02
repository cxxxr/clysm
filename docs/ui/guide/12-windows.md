# 12. ウィンドウ

[目次](../README.md) | 前: [ストリームペインとインタラクタ](11-streams.md) | 次: [コンポーネントとマークアップ](13-components.md)

ページの中に、移動や大きさの変更ができるウィンドウを開けます。CAPI の複数のトップレベルウィンドウにあたります。

## 12.1 ウィンドウを開く

`display` に `:window t` を渡すと、インターフェースをアプリケーションの上のウィンドウに表示します。

```lisp
;;; example: windows
(define-interface note-window ()
  ()
  (:panes (text multi-line-text-input-pane :text "メモ"))
  (:default-initargs :title "メモ"))

(display (make-instance 'note-window) :window t :x 40 :y 40 :width 300 :height 200)
(display (make-instance 'note-window :title "もう1つのメモ") :window t)
```

| 引数 | 意味 |
|---|---|
| `:x`、`:y` | 左上の位置（ピクセル）。省くと、前のウィンドウから少しずらした位置 |
| `:width`、`:height` | 大きさ（既定は 480 × 320） |

ユーザーは次の操作ができます。

- 見出しをドラッグして移動する
- 右下の角をドラッグして大きさを変える
- 見出しのダブルクリックか □ ボタンで、ページいっぱいに広げる（もう一度で戻す）
- × ボタンで閉じる
- クリックしたウィンドウが一番上に来る

## 12.2 プログラムから操作する

| 関数 | 意味 |
|---|---|
| `(interface-window interface)` | インターフェースのウィンドウ（なければ `nil`） |
| `window-x`、`window-y`、`window-width`、`window-height` | 位置と大きさ（`setf` できる） |
| `window-maximized` | 広げているか（`setf` できる） |
| `(raise-interface interface)` | 一番上にする |
| `(tile-windows)` | ウィンドウを並べて画面を埋める |
| `(cascade-windows)` | ウィンドウを少しずつずらして重ねる |
| `(quit-interface interface)` | 閉じる（`:confirm-destroy-function` が偽を返せば閉じない） |
| `*windows*` | 開いているウィンドウのリスト |

```lisp
;;; continued
(tile-windows)
(setf (window-width (interface-window (first *interfaces*))) 400)
```

ウィンドウを閉じると、インターフェースの `:destroy-callback` が呼ばれます。

## 12.3 ドッキング

`docking-layout` は、見出し付きのペインを並べるレイアウトです。見出しの ⇱ ボタンを押すと、そのペインがウィンドウに取り出されます。ウィンドウを閉じると、ペインは元の場所に戻ります。ペインそのものが移動するので、中の状態（入力した文字や選択）は保たれます。

```lisp
;;; example: docking
(define-interface ide ()
  ()
  (:panes
   (files list-panel :items '("main.lisp" "util.lisp"))
   (editor editor-pane :text "(defun main ())")
   (output title-pane :text "出力"))
  (:layouts
   (main docking-layout '(("ファイル" files) ("エディタ" editor) ("出力" output))
         :orientation :row)))

(display (make-instance 'ide))
```

## 12.4 ウィンドウとダイアログの違い

| | ウィンドウ（`display :window t`） | モーダルでないダイアログ（`display-dialog :modal nil`） | ダイアログ（`display-dialog`） |
|---|---|---|---|
| 移動・大きさの変更 | できる | できない | できない |
| ほかの操作 | できる | できる | できない |
| 答え（継続） | なし | あり | あり |

デスクトップ版でも、ウィンドウはアプリケーションのウィンドウの中に開きます（OS の別ウィンドウにはなりません）。

## 12.5 アプリケーションのウィンドウ

ここまでのウィンドウはページ（アプリケーションのウィンドウ）の中に開きます。アプリケーションそのもののウィンドウ（OS のウィンドウ）は、ページに表示したインターフェース（`display` の `container` が既定の `"#app"`）が受け持ちます。これを**メインのインターフェース**と呼び、`interface-main` が真になります。

| 初期化引数 | 意味 |
|---|---|
| `:title` | OS のウィンドウのタイトル（日本語も使えます） |
| `:best-width`、`:best-height` | 最初のウィンドウの大きさ（ピクセル） |
| `:min-width`、`:min-height` | ウィンドウをこれより小さくできなくなります |
| `:icon` | ウィンドウのアイコンにする PNG ファイルのパス |
| `:confirm-destroy-function` | 閉じる前にインターフェースを引数に呼ばれる関数。偽を返すと閉じません |

大きさ、最小の大きさ、アイコンは、Clairn のネイティブ描画で OS のウィンドウに付きます（ブラウザではタイトルだけです）。

### 終わり方

| 関数・変数 | 意味 |
|---|---|
| `(quit-application &key confirm)` | すべてのインターフェースを閉じ（`:destroy-callback` が呼ばれます）、アプリケーションを終えます。`:confirm` が真なら、先に確かめる関数に聞きます |
| `*confirm-quit-function*` | `nil` か、引数のない関数。`quit-application :confirm t` が最初に呼び、偽なら終えません |
| `(quit-interface interface &key force)` | インターフェースを閉じます。`:force` が偽なら `:confirm-destroy-function` に聞きます。メインのインターフェースを閉じると、アプリケーションも終わります |

ユーザーが OS のウィンドウの閉じるボタンを押す（ウィンドウマネージャが閉じるように求める）と、`(quit-application :confirm t)` が呼ばれます。すぐには終わりません。

確かめる関数は、その場で答えを返すか、ダイアログで聞くこともできます。ダイアログの答えは後で来るので、関数はまず偽を返して終わるのを止め、終えると決まったら自分で `quit-application`（`:confirm` なし）を呼びます。

```lisp
(defun ask-unsaved (interface)
  (if (not (dirty-p))
      t
      (progn
        (display-dialog (make-instance 'unsaved-dialog)
                        :continuation (lambda (answer)
                                        (case answer
                                          (:save (save-all) (quit-application))
                                          (:discard (quit-application)))))
        nil)))

(display (make-instance 'notes :title "Notes" :best-width 1100 :best-height 720
                               :min-width 640 :min-height 400 :icon "notes.png"
                               :confirm-destroy-function #'ask-unsaved))
```

メニューの「終了」も `(quit-application :confirm t)` を呼ぶと、閉じるボタンと同じに確かめられます。Clairn のネイティブ描画では、アプリケーションが終わるとウィンドウが閉じ、`run-application` が戻ります。デスクトップ版（Electron）では Electron のアプリケーションが終わります。
