# 14. デスクトップアプリケーション

[目次](../README.md) | 前: [コンポーネントとマークアップ](13-components.md) | 次: [開発とテスト](15-development.md)

同じプログラムを、Electron を使ったデスクトップアプリケーションとして動かせます。

Electron も Node.js も使わず、Clairn のエンジンで描く1つの実行ファイルにすることもできます。そちらは [ネイティブのデスクトップアプリケーション（Clairn）](18-native.md) を見てください。

## 14.1 仕組み

`ui/electron/` は、アプリケーションに固有のものを何も含まない Electron の殻です。`main.js` がウィンドウを開いてページ（`index.html`）を表示し、`preload.js` がページに `desktop` オブジェクトを渡します。プログラムの側では `ui/desktop.lisp` が、`desktop` があればバックエンドを `desktop-backend` にします。

| | ブラウザ | デスクトップ |
|---|---|---|
| バックエンド | `dom-backend` | `desktop-backend`（`dom-backend` のサブクラス） |
| `(desktop-p)` | 偽 | 真 |
| メニューバー | ページの上部（`:menu-bar` を指定したとき） | アプリケーションのメニューバー |
| エラーのリスタート | ページ内のダイアログ | ネイティブのメッセージボックス |
| ファイル | メモリの中、パスを入力するダイアログ | 読み書き、ネイティブのダイアログ |

`desktop.lisp` はブラウザでは何もしないので、両方で動かすプログラムは常に `desktop.lisp` と一緒にコンパイルしてかまいません。`(desktop-p)` で分岐できます。

## 14.2 作る

`tools/new-ui-app.sh` で作ったプロジェクトなら、`./build-desktop.sh` で `build-desktop/` に作られます。

```
$ ./build-desktop.sh
$ (cd build-desktop && npm start)
```

`build-desktop/` には、ビルドしたページ、`main.js`、`preload.js`、`desktop/package.json` が入ります。名前とウィンドウの大きさは `desktop/package.json` で決めます。

```json
{
  "name": "my-app",
  "productName": "My App",
  "main": "main.js",
  "window": {
    "width": 800, "height": 600, "minWidth": 400, "minHeight": 300,
    "backgroundColor": { "light": "#f4f4f2", "dark": "#1b1c1e" }
  },
  "scripts": { "start": "electron ." },
  "devDependencies": { "electron": "45.3.1" }
}
```

`"window"` に `"resident": true` を加えると、アプリケーションは常駐します。

- ウィンドウを閉じても終了せず、隠れるだけです。
- アプリケーションのデータのディレクトリにある Unix ドメインソケット `resident.sock` で、`show`（ウィンドウを出す）、`hide`、`stop`（終了する）と `open ファイル`（ページの `desktop.onOpen` に渡す）の行を受け付けます。2度目の起動も、そのファイルを開いてウィンドウを出します。
- ページが `desktop.call('quit')` で終了すると、すぐにウィンドウを隠したまま起動し直します。次にクライアントが呼んだときも待たせないためです。
- コマンドラインに `--hidden` を付けると、ウィンドウを出さずに起動します。

一度起動しておけば、ソケットに1行送るだけのクライアントでウィンドウがすぐに出ます（Lem（cxxxr/lem の `frontends/clysm/desktop/lem`）で最初のフレームまで約 20 ミリ秒）。毎回プロセスを起動すると、空のウィンドウを出す Electron だけで約 0.1 秒、Wasm のイメージを作り直すのにさらに 0.1 秒以上かかります。

配布用のパッケージ（インストーラ）を作るには、`build-desktop/` に electron-builder などのツールを加えてください。

## 14.3 メニューバー

`(install-commands *backend* :edit-label "編集" :view-label "表示" :quit-label "終了")` は、アプリケーションのメニューバーを作ります。

- インターフェースのメニュー（`:menu-bar`）と、`:menu` を持つコマンドのメニュー
- その後に、標準の「編集」（コピー、貼り付けなど）と「表示」（再読み込み、開発ツール、拡大など）のメニュー
- 最初のメニューの最後に「終了」

メニューバーは状態に追従します。項目の有効・無効やチェックマークが変わると、メニューバーも変わります。キーはネイティブのメニューが処理します。

## 14.4 ファイルとダイアログ

ファイルの関数（`read-file`、`write-file`、`choose-file-to-open`、`choose-file-to-save`、`choose-directory`）は、どのバックエンドでも使えます（[ダイアログ](09-dialogs.md)）。デスクトップ版では、ファイルを実際に読み書きし、ダイアログは Electron のネイティブのものです。次の関数もどのバックエンドでも呼べ、デスクトップ版では Electron のものを使います。

| 関数 | 意味 | デスクトップ版 | ほかのバックエンドの既定 |
|---|---|---|---|
| `(user-data-file name)` | アプリケーション用のデータのディレクトリにあるファイル `name` のパス | Electron の `userData` | この実行の間だけメモリに保たれるファイルの名前（`"user-data/NAME"`） |
| `(message-box message &key detail buttons type cancel)` | メッセージボックス。押されたボタンの番号を返す | Electron のメッセージボックス | ページの中のダイアログ（[9.7](09-dialogs.md)） |
| `(add-recent-document path)` | 最近使ったファイルに加える | OS の一覧 | 何もしない |

Clairn のネイティブのアプリケーションでの動きは [18.10](18-native.md) にあります。バックエンドを作るときのメソッドは `backend-user-data-file`、`backend-message-box`、`backend-add-recent-document` です。

デスクトップ版のダイアログは、ブラウザのダイアログと違って答えを返すまで待ちます（Electron の同期呼び出しです）。選ばれたパスを継続に渡し、返り値としても返します（ほかのバックエンドでは `nil` を返すので、両方で動かすプログラムは `:continuation` を使ってください）。`quit-application` は Electron のアプリケーションを終えます（[ウィンドウ](12-windows.md)）。

```lisp
(define-command (save-as :menu "ファイル" :label "名前を付けて保存…" :key "CmdOrCtrl+Shift+S"
                         :enabled (desktop-p))
    ()
  (choose-file-to-save :default-name "notes.txt" :filters '(("テキスト" "txt"))
                       :continuation (lambda (path)
                                       (when path
                                         (restart-case (write-file path *text*)
                                           (retry () :report "もう一度保存する" (save-as)))))))
```

書き込みに失敗すると `desktop-file-error` が通知され、リスタート（「もう一度保存する」とキャンセル）を選ぶメッセージボックスが出ます。

`examples/todo/todo.lisp` は、ブラウザでは `localStorage` に、デスクトップではファイルに保存する例です。

## 14.5 テストのための設定

環境変数 `CLYSM_USER_DATA` を設定すると、`user-data-file` のディレクトリがそこに変わります。テストで実際のデータを汚さないために使います。
