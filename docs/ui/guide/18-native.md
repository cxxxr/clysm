# 18. ネイティブのデスクトップアプリケーション（Clairn）

[目次](../README.md) | 前: [付録: CAPI・CLIM との対応](17-capi-and-clim.md)

この章では、ui のプログラムを **1つの実行ファイル** にして、ブラウザも Electron も Node.js もなしに動かす方法を説明します。画面を描くのは [Clairn](https://github.com/cxxxr/clairn)（Common Lisp で書いた Web ブラウザ）のエンジンで、プログラムは clysm のネイティブ版（[docs/NATIVE.md](../../NATIVE.md)）で C にしてからコンパイルします。

この章のコマンドとファイルは Clairn のリポジトリにあります。ui の側（このマニュアルのほかの章）はそのまま使えます。

## 18.1 3つの動かし方

同じプログラムを3つの方法で動かせます。

| | ブラウザ | デスクトップ（Electron、[14章](14-desktop.md)） | ネイティブ（Clairn、この章） |
|---|---|---|---|
| 配るもの | `.wasm` と HTML | Electron とページ | 実行ファイル1つ（と共有ライブラリ） |
| 描くもの | ブラウザ | Chromium | Clairn（HTML と CSS のサブセット、自前のレイアウトと描画） |
| 実行時に要るもの | ブラウザ | Electron（Node.js を含む） | glibc、X11 か Wayland、OpenGL/Vulkan、fontconfig、FreeType、HarfBuzz |
| 開発中の実行 | ブラウザで開く | `npm start` | SBCL の上で動かす（`clairn-ui run`）。コードの保存がそのまま反映される |
| 対応する OS | ブラウザのあるところ | Electron のあるところ | Linux（x86-64）。macOS（arm64）もテストは通るが、配布の道具は Linux のみ |
| 大きさ（例） | 数 MB | 100 MB 以上 | 実行ファイル 150〜190 MB、tar.gz で 55 MB ほど |

ネイティブ版の利点は、実行時に JavaScript のエンジンも Chromium もないことです。起動は1秒ほどで、描くのは Clairn が知っている範囲の HTML と CSS だけです。開発中は、同じ Clairn を **SBCL の上で** 動かします。こちらは数秒で起動し、Lisp のファイルやスタイルシートを保存すると、動いているウィンドウにすぐ反映されます。実行ファイルを作るのは配るときだけです。

## 18.2 用意するもの

- **Clairn** のチェックアウト。以下では `~/src/clairn` に置いたものとします。
- **clysm** のチェックアウト（既定は `~/src/clysm`。ほかの場所なら環境変数 `CLYSM` にそのディレクトリか `bin/clysm` を設定します）。
- **SBCL** と Quicklisp（開発中の実行に使います）。
- 共有ライブラリ: SDL3、SDL3_image、FreeType、HarfBuzz、fontconfig（`fc-match`）、OpenSSL、zlib。
- 実行ファイルを作るときは **GCC**（15 で確かめています）と、数 GB のメモリ。

`clairn-ui` コマンドは Clairn の `bin/clairn-ui` です。PATH の通ったディレクトリからリンクしておくと便利です。

```sh
ln -s ~/src/clairn/bin/clairn-ui ~/.local/bin/clairn-ui
clairn-ui help
```

## 18.3 はじめてのアプリケーション

### プロジェクトを作る

```
$ clairn-ui new notes
made notes: notes.asd, src/, css/, clairn-ui.sexp, README.md
  cd notes && /home/you/src/clairn/bin/clairn-ui run --watch
```

名前は小文字の英字で始まり、小文字の英字、数字、`-` だけからなるものにします。2つめの引数でディレクトリを指定できます（`clairn-ui new notes ~/work/notes`）。最後の行が次に打つコマンドです。

### 動かす

```sh
cd notes
clairn-ui run --watch --swank 4005
```

最初の1回は Clairn と ui をコンパイルするので十数秒かかります。2回めからは数秒でウィンドウが開きます。

- `--watch`: Lisp のファイルを保存すると、コンパイルして動いているプログラムに読み込み、すべてのコンポーネントを描き直します。
- `--swank PORT`: Swank のサーバーを立てます。SLIME から `M-x slime-connect` でつなげます。
- `--width W --height H --title T`: ウィンドウの大きさとタイトル（なければ `clairn-ui.sexp` の値）。
- `-C DIR`: カレントディレクトリでないプロジェクトを動かします。`.asd` が複数あるときは `--system NAME` で選びます。

### 動いているプログラムを変える

**スタイルシート** は `--watch` がなくても、保存すると1秒ほどで画面が変わります。`css/app.css` の `--ui-accent` を変えてみてください。

**Lisp のファイル** は `--watch` のとき、保存すると読み込み直されます（ログに `clairn-ui: reloaded in 13 ms` のように出ます）。コンパイルできなかったときは、ファイル、行、メッセージが出て、ウィンドウは前のコードのまま動き続けます。直して保存し直せばよいだけです。

```
clairn-ui: reload failed (src/main.lisp):
  src/main.lisp: error: READ error during COMPILE-FILE (at line 76)
  (the window keeps the code it had; save the file again to retry)
```

**式を評価する** には、SLIME で `C-c C-c` や REPL を使うか、シェルから `clairn-ui eval` を使います。式はエントリーポイントのパッケージで評価され、評価のあとでウィンドウが描き直されます。

```sh
clairn-ui eval '(setf *status* "hello from eval")'
```

コールバックはシンボルで渡すと、関数を定義し直したときに新しい定義が使われます（`:print-function 'item-title`。`#'item-title` だと古い関数を持ち続けます）。インターフェースのペインやレイアウトを変えたときは、インターフェースを作り直します。`defstate` の変数の値はそのまま残ります。

```lisp
(clairn-ui/dev:restart-application)
```

### 実行ファイルを作る

```sh
clairn-ui build               # build/notes を作る
clairn-ui build -O 1          # C のコンパイルを軽くする（開発中の確かめに）
./build/notes
```

実行ファイルの作成には時間とメモリがかかります。毎回すべてをコンパイルし直します。

| 測ったもの | 時間 | メモリ |
|---|---|---|
| `clairn-ui new` のノートのアプリケーション（`-O 2`） | 6分40秒ほど（CPU 時間は34分） | 最大 3.2 GB |
| Clairn の例のエディタ（`ui-backend/examples/editor.lisp`） | 9分ほど | |

`-O 1` は C のコンパイルを半分ほどの時間にします。出力の名前は `-o OUT`、ログは `OUT.log` に残ります。失敗したときは、ログのうちプロジェクトのファイルにかかわる行とエラーが表示されます。同時に動く作成は1つだけです（ほかの作成が終わるのを待ちます）。並列に動かす C のコンパイルの数は `CLYSM_NATIVE_JOBS`（既定は 8）で変えられます。

できた実行ファイルにはスタイルシートが含まれます。SDL3 などのライブラリは起動したときに `dlopen` で読み込みます。

## 18.4 プロジェクトの中身

```
notes/
  notes.asd          ASDF のシステム
  src/package.lisp   パッケージ（ui を use する）
  src/main.lisp      状態、コマンド、インターフェース、main
  css/app.css        見た目
  clairn-ui.sexp     ウィンドウのタイトルと大きさ
  README.md
```

`notes.asd` は次のようになっています。`:entry-point` が、起動したときに呼ばれる関数です。ソースファイルは `src` のモジュールに、スタイルシートは `css` のモジュールに `(:static-file "名前.css")` として加えます。スタイルシートは書かれた順に読み込まれます。

```lisp
(defsystem "notes"
  :depends-on ("clysm-ui")
  :entry-point "notes:main"
  :components ((:module "src" :serial t
                :components ((:file "package")
                             (:file "main")))
               (:module "css"
                :components ((:static-file "app.css")))))
```

`main` はふつうの ui のプログラムと同じです。

```lisp
(defun main ()
  (display (make-instance 'main-window))
  (install-commands *backend*))
```

`clairn-ui.sexp` はウィンドウの最初の設定です。ないときは、タイトルがシステムの名前、大きさが 1024×768 になります。

```lisp
(:title "Notes" :width 960 :height 640)
```

インターフェースの `:best-width`、`:best-height`、`:min-width`、`:min-height`、`:icon` も使えます（[12.5](12-windows.md#125-アプリケーションのウィンドウ)）。

### 画像などのファイル

実行ファイルの横に置くファイル（画像、データ）のディレクトリを **リソースのディレクトリ** と呼びます。環境変数 `CLAIRN_UI_RESOURCES` があればそこ、なければ実行ファイルの `../share/NAME/` です（18.9 の配布の形）。ページの URL はこのディレクトリなので、CSS の `url(logo.png)` やマークアップの `(:img :src "logo.png")` はここのファイルを指します。Lisp からは `(clairn-ui/window:resource-file "data.txt")` でパスを得られます。

### 設定を保存する

`stored-text` と `store-text`（[9章](09-dialogs.md)）は、`$CLAIRN_UI_DATA`、なければ `$XDG_DATA_HOME/clairn-ui`、なければ `~/.local/share/clairn-ui` のファイルに書きます。

## 18.5 見た目

[16章](16-styling.md) のテーマの変数（`--ui-accent`、`--ui-bg`、`--ui-surface`、`--ui-fg`、`--ui-font`、`--ui-radius` など）とクラスがそのまま使えます。テンプレートの `css/app.css` が例です。

```css
.app {
  --ui-accent: #2f6f5e;
  --ui-radius: 6px;
}
.status-bar {
  background: #fff3c4;
}
```

環境変数 `CLAIRN_UI_CSS` にスタイルシートのパスを（`:` で区切って）設定すると、アプリケーションのスタイルシートのあとに読み込まれます。保存すると読み込み直されるので、作った実行ファイルの見た目を試すのにも使えます。

```sh
CLAIRN_UI_CSS=~/tweak.css ./build/notes
```

Clairn は Chrome と同じ結果になるように作られていますが、CSS のすべてを実装してはいません。ブラウザで作った見た目が違って見えるときは、[18.10](#1810-できること-できないこと) と Clairn の `scripts/layout-diff` を見てください。

## 18.6 ウィンドウ、終了、ファイル

ウィンドウの閉じるボタンは `(quit-application :confirm t)` を呼びます（[12.5](12-windows.md#125-アプリケーションのウィンドウ)）。保存していない変更があるときに確かめるには、インターフェースに `:confirm-destroy-function` を渡します。ダイアログの答えは後で来るので、関数はまず `nil` を返して閉じるのを止め、終えると決まったら自分で `quit-application` を呼びます。

```lisp
(defstate *dirty* nil)

(defun confirm-close (interface)
  (declare (ignore interface))
  (or (not *dirty*)
      (progn
        (prompt-for-confirmation "保存せずに終了しますか？"
                                 :continuation (lambda (yes okp)
                                                 (when (and okp yes)
                                                   (quit-application))))
        nil)))

(define-command (quit :menu "File" :label "終了" :key "CmdOrCtrl+Q") ()
  (quit-application :confirm t))

(define-command (save-as :menu "File" :label "名前を付けて保存…" :key "CmdOrCtrl+Shift+S") ()
  (choose-file-to-save :default-name "notes.txt" :filters '(("テキスト" "txt"))
                       :continuation (lambda (path)
                                       (when path
                                         (write-file path (current-text))
                                         (setf *dirty* nil)))))
```

インターフェースの `:default-initargs` に `:confirm-destroy-function 'confirm-close` を加えます。`prompt-for-confirmation` の継続は **2つ** の引数（答えと、答えたか）で呼ばれることに気をつけてください（`(lambda (yes) ...)` と書くと、答えたときに引数の数のエラーになります）。

ファイルを選ぶダイアログ（`choose-file`、`choose-file-to-save`、`choose-directory`）は OS のダイアログです（Linux では XDG デスクトップポータル）。ポータルがない環境や `CLAIRN_FILE_DIALOG=builtin` のときは、パスを入力するダイアログになります。`read-file` と `write-file` は UTF-8 のテキストを読み書きします。クリップボードは OS のクリップボードです。

`install-commands` は、ウィンドウの上端にメニューバーを作り、コマンドのキー（`CmdOrCtrl+N` など）をウィンドウに結び付けます。GTK のアプリと同じく、メニューバーはウィンドウの中に描かれ、開いたメニューは OS のポップアップのウィンドウ（Wayland の xdg_popup、X11 のオーバーライドリダイレクトのウィンドウ）に出ます。インターフェースのメニューバー（`:menu-bar`）の中身がそこに並び、最初のメニューの最後に「Quit」、続いて標準の「Edit」と「View」が付きます（名前は `install-commands` の `:edit-label`、`:view-label`、`:quit-label`）。開き方はマウス（押して開く、開いている間は横に動かすと切り替わる、外を押すと閉じる）、F10、Alt（Alt だけを押して離すとメニューバー、Alt と下線の文字でそのメニュー）、矢印、Enter、Escape です。項目の有効・無効やチェックマークは、開いている間も状態に追従します。右クリックのメニュー（`popup-menu`、`:pane-menu`、プレゼンテーションのメニュー）も同じポップアップに出ます。ウィンドウの端では、メニューは向きを変えて開きます（右に入らなければ左、下に入らなければ上）。ポップアップを作れないとき（ウィンドウのないテストなど、Clairn の `CLAIRN_UI_MENUS=page`）は、同じメニューをウィンドウの中に重ねて描きます。

設定や詳細を OS の別のウィンドウに出すには `(display interface :window :system)` です（[12.6](12-windows.md#126-os-の別のウィンドウ)）。ウィンドウごとに Clairn のページが 1 つでき、状態はプログラムに 1 つなので、片方で変えたものはもう片方にもすぐ描かれます。そのウィンドウの閉じるボタンは `quit-interface`（`:confirm-destroy-function` を通ります）、コマンドのキーはどのウィンドウでも効き、ファイルのダイアログはそれを開いたウィンドウに付きます。Clairn の `ui-backend/examples/windows.lisp` が例です。

## 18.7 多くの行と重い処理

### 長いリスト

何千もの項目は、`list-panel` に `:virtual t` を付けるか（[5章](05-panes.md)）、マークアップで `virtual-list` を使います（[13章](13-components.md)）。見えている行だけがページに置かれるので、項目の数によらず速く描けます。

### 時間のかかる処理

ui のプログラムは1つのスレッドで動き、コールバックが戻るまで画面は止まります。検索のように時間のかかる処理は、別のスレッドで動かし、終わったかをフレームごとに確かめます。この2つは Clairn の関数です（SBCL ではスレッド、ネイティブ版では OS のスレッド）。

| 関数 | すること |
|---|---|
| `(clairn.platform:run-in-background function)` | `function` を別のスレッドで呼び、ハンドルを返す |
| `(clairn.platform:background-result handle)` | 3つの値: 終わったか、`function` の値、エラー。終わっていなければ `nil`。終わっていれば `t` と値と `nil`。エラーで終わったときは `t`、`nil`、そのコンディション |
| `(clairn-ui/window:poll-while function &optional (interval 16))` | `function` を、真を返す間、フレームの前に（`interval` ミリ秒ごとに）呼ぶ |

```lisp
(defun count-matches (text)
  (let* ((lines (copy-list *lines*))          ; いまの値を渡す
         (handle (clairn.platform:run-in-background
                  (lambda () (count-if (lambda (line) (search text line)) lines)))))
    (setf *matches* :running)
    (clairn-ui/window:poll-while
     (lambda ()
       (multiple-value-bind (done n error) (clairn.platform:background-result handle)
         (cond ((not done) t)                  ; まだ: また呼ばれる
               (error (setf *matches* (format nil "検索できません: ~A" error)) nil)
               (t (setf *matches* n) nil)))))))
```

値が `nil` になる処理でも、3つ目の値でエラーと区別できます（2つの値だけを受け取る書き方もそのまま動きます）。

別のスレッドの関数は、`defstate` の変数や画面に触らず、値を返すだけにします。結果を状態に入れるのは `poll-while` の関数（画面のスレッド）です。Clairn の例のエディタでは、1万行の検索がこの形で 70〜120 ms かかり、その間も入力のフレームは 2〜4 ms で描かれます。

### 自分で描く要素（ネイティブ要素）

エディタの本文のように、DOM の要素を何千も作るより自分で描くほうが速いところは、要素を1つ置いて、その中を Lisp で描けます。描くのは Clairn の `clairn.native-element` パッケージの関数です。

```lisp
(defstruct view element (top 0))

(defmethod clairn.native-element:native-paint ((view view) width height)
  ;; 要素の中を描く（座標は要素の左上から）
  (let ((font (clairn.native-element:native-font '(:monospace) 13)))
    (clairn.native-element:native-rect 0 0 width height '(#x20 #x22 #x26))
    (clairn.native-element:native-text 8 20 "hello" font '(#xd8 #xd8 #xd4))))

(defmethod clairn.native-element:native-event ((view view) event)
  ;; 真を返すと、イベントはここで使われたことになる
  (case (first event)
    (:wheel (incf (view-top view) (third event))
            (clairn.native-element:native-invalidate (view-element view))
            t)))

(defun mounted (node)
  (clairn.native-element:attach-native-element node (make-view :element node)))

;; マークアップの中で
(:div :class "body" :on-mount #'mounted)
```

| 名前 | 内容 |
|---|---|
| `native-paint (object width height)` | 描く（総称関数） |
| `native-event (object event)` | イベント。`(:mouse-down x y button count ctrl shift alt meta)`、`(:mouse-up ...)`、`(:mouse-move x y)`、`(:wheel dx dy x y)`、`(:key name ctrl alt shift)`、`(:text string)`、`(:focus)`、`(:blur)` |
| `native-intrinsic-size (object)` | 要素の中身の大きさ |
| `native-rect`、`native-rrect`、`native-border`、`native-text`、`native-image`、`native-clip` | 描く関数 |
| `native-invalidate (element)` | 描き直させる |
| `native-size-changed (element)` | 中身の大きさが変わったことを知らせる |
| `native-font (families size &key weight italic)` | フォント。幅は `clairn.platform:text-width`、`font-ascent`、`font-descent` |

使った例は Clairn の `ui-backend/examples/editor.lisp`（`CLAIRN_NATIVE_BODY=1` のとき本文をこの方法で描きます）です。同じエディタで、要素で描く本文とネイティブ要素の本文を比べると、最初のフレームが 595 ms から 14 ms に、1文字の入力が 4 ms から 1 ms になりました。

ネイティブ要素や `run-in-background` を使うと、そのプログラムは Clairn でしか動きません（ブラウザや Electron では、これらのパッケージがありません）。

## 18.8 速さを測る

- 環境変数 `CLAIRN_FRAME_LOG=FILE` を設定すると、フレームごとに、きっかけのイベント、全体の時間、その内訳（アプリケーション、スタイル、レイアウト、描画、画面への転送、その他）を1行ずつ書きます。

  ```sh
  CLAIRN_FRAME_LOG=/var/tmp/frames.log clairn-ui run
  ```

- Clairn の `scripts/ui-sbcl` は、ui のプログラムを SBCL で動かして、決まった操作の時間を測ります（`sb-sprof` も使えます）。例のエディタを測るには、Clairn のディレクトリで次のようにします。

  ```sh
  SDL_VIDEO_DRIVER=offscreen scripts/ui-sbcl --main '(clairn-ui/bench:run)' '' \
    ui-backend/examples/editor.css ui-backend/examples/editor.lisp ui-backend/examples/bench.lisp
  ```

目安として、例のエディタ（ネイティブ版、GPU で描画）のフレームの時間は、本文の入力 1 ms 以下、コマンドパレットを開く 2〜4 ms、スクロール 1〜6 ms、フォルダの開閉 3〜7 ms です。遅いときは、次を確かめてください。

- 多くの行を作っていないか（`virtual-list`、ネイティブ要素）。
- 1つのキーで多くの `defstate` を変えて、多くのコンポーネントを描き直していないか（[4章](04-state.md)）。
- コールバックで時間のかかる処理をしていないか（18.7）。

## 18.9 配る

`clairn-ui package` が、実行ファイルを配れる形にします（Clairn の `scripts/ui-package`）。

```sh
clairn-ui package build/notes dist --name notes --title Notes \
  --icon icon.png --resources resources --comment "メモを書く"
```

```
dist/notes/                 そのまま動くディレクトリ（AppImage の AppDir の形）
  AppRun                    ./AppRun で起動
  install.sh                ~/.local に入れる（PREFIX=/usr/local sudo ./install.sh、--uninstall）
  notes.desktop、notes.png
  README.md                 必要なもの、入れ方
  usr/bin/notes
  usr/lib/notes/            同梱する共有ライブラリ（SDL3、SDL3_image、OpenSSL など）
  usr/share/notes/          リソースのディレクトリ（--resources の中身、--font のフォント）
  usr/share/applications/、usr/share/icons/hicolor/
dist/notes-x86_64.tar.gz
```

| オプション | 意味 |
|---|---|
| `--name NAME` | プログラムの名前（必須） |
| `--title TITLE`、`--comment TEXT`、`--categories LIST` | メニューに出る名前、説明、分類（`.desktop`） |
| `--icon PNG` | アイコン（各大きさに縮小します） |
| `--resources DIR` | リソースのディレクトリに入れるファイル |
| `--font FILE` | 同梱するフォント（何度でも） |
| `--lib SONAME` | 同梱する共有ライブラリを足す（何度でも） |
| `--no-tarball` | tar.gz を作らない |
| `--appimage` | AppImage も作る（`appimagetool` か `$APPIMAGETOOL` が要る） |

Clairn の例のアドレス帳では、実行ファイルが 148 MB、同梱するライブラリが 25 個で 15 MB、tar.gz が 56 MB でした。起動してウィンドウが出るまで 1 秒かかりません。

**同梱しないもの**: glibc、OpenGL/Vulkan、X11 と Wayland、音、fontconfig、FreeType、HarfBuzz、D-Bus、zlib は配る先のシステムのものを使います。そのため、**作ったマシンと同じか新しい glibc** が要ります（Ubuntu の SDL3 は glibc 2.43 を求めます）。古いシステムに配るには、古い glibc のマシンで SDL3 を作って入れ、そこで作ります。必要なものは `dist/notes/README.md` に書かれます。

**フォント** は fontconfig で探します。決まったフォントで見せたいときは `--font` で同梱します。

## 18.10 できること、できないこと

| 機能 | ネイティブ（Clairn） | Electron | ブラウザ |
|---|---|---|---|
| ペイン、レイアウト、コマンド、プレゼンテーション、描画 | ○ | ○ | ○ |
| ページの中のダイアログ（`prompt-for-*`）、エラーのダイアログ | ○ | ○ | ○ |
| ファイルを選ぶダイアログ | OS（ポータル）、なければパスの入力 | OS | ブラウザ |
| `read-file`、`write-file` | ○ | ○ | — |
| クリップボード | OS | OS | ブラウザ（読み取りは許可が要る） |
| メニューバー | ウィンドウの上端に描き、メニューは OS のポップアップのウィンドウ（GTK と同じ形） | OS のメニュー | ページの中 |
| 右クリックのメニュー（`popup-menu`） | OS のポップアップのウィンドウ | ページの中 | ページの中 |
| キーボードショートカット | ○ | ○ | ○（ブラウザのキーと重なるものは除く） |
| ウィンドウの大きさ、最小の大きさ、アイコン | ○ | ○ | タイトルだけ |
| 閉じるときに確かめる | ○ | ○ | — |
| 複数の OS のウィンドウ（`display :window :system`、[12.6](12-windows.md#126-os-の別のウィンドウ)） | ○ | — （ページの中のウィンドウ） | — （ページの中のウィンドウ） |
| `message-box` | OS（下）、なければページの中のダイアログ | OS | ページの中のダイアログ、`alert`、`prompt` |
| `user-data-file` | データのディレクトリ（下） | ○ | この実行の間だけ |
| `add-recent-document` | `~/.local/share/recently-used.xbel` | ○ | — |
| ウィンドウのクラス（Wayland の app_id、X11 の WM_CLASS） | プログラムの名前（下） | ○ | — |
| 日本語などの入力メソッド（変換中の文字の表示） | ○（変換中の文字を下線付きで描き、候補は入力の位置に出る） | ○ | ○ |
| ファイルのドラッグ＆ドロップ（`:drop-callback`） | ○ | ○ | ○（ファイルの名前だけ） |
| 自分で描く要素、別のスレッド | ○（18.7） | — | — |

Clairn での `message-box` は OS のメッセージボックス（SDL3。Linux では zenity、kdialog、X11 の順）で、押されるまで待ちます。`type` の `"error"` と `"warning"` はその種類のアイコンに、ほかは情報になります。題名はウィンドウの題名です。zenity も kdialog もなく X11 のディスプレイもないときと、環境変数 `CLAIRN_MESSAGE_BOX=builtin` のときは、ページの中のダイアログを出してすぐに `cancel` を返します（Clairn は処理の途中で待てません）。

`user-data-file` のディレクトリは `store-text` と同じ（`CLAIRN_UI_DATA`、なければ `$XDG_DATA_HOME/clairn-ui`、それもなければ `~/.local/share/clairn-ui`）で、なければ作ります。`add-recent-document` は GTK と同じ形で `recently-used.xbel` に足すので、GTK のファイルダイアログや GNOME の「最近使用したファイル」に出ます。

ウィンドウのクラスは、`clairn-ui run` ではシステムの名前、作った実行ファイルでは実行ファイルの名前です（`clairn-ui package` の `.desktop` の `StartupWMClass` と同じ）。違う名前にするには `clairn-ui.sexp` に `:app-id "notes"` を書きます。

## 18.11 困ったとき

**`clairn-ui build` が失敗する**: 表示されたエラーと `build/notes.log` を見ます。多いのは、SBCL では動くが clysm がまだ扱えないコードです。ネイティブ版では、clysm の fixnum が 31 ビットであること、深い再帰を避けることにも気をつけてください。`clairn-ui run` は SBCL なので、`build` で初めてわかる問題があります。配る前に一度作って確かめます。

**作成が遅い、メモリが足りない**: 毎回すべてをコンパイルします（6〜9分、3 GB 以上）。開発中は `clairn-ui run` を使い、作るのは確かめるときだけにします。`-O 1` で C のコンパイルが半分ほどになります。ほかの重い処理と同時に動かさないでください。

**`MESA: info: ...` のような行が出る**: GPU のドライバのメッセージです。実行ファイルは `MESA_LOG_LEVEL` がなければ `warning` にしますが、開発中（SBCL）には出ることがあります。動きには関係ありません。

**`libSDL3.so.0` が見つからない**: 開発のマシンでは SDL3 と SDL3_image を入れます。配った先では `AppRun`（または `install.sh` で入れた `bin/NAME`）から起動すると、同梱した `usr/lib/NAME/` が使われます。`usr/bin/NAME` を `usr/lib/NAME/` から離れた場所に移さないでください。

**スタイルシートを変えても、Lisp を変えても反映されない**: Lisp は `--watch` のときだけ読み込み直されます。関数を `#'名前` で渡したコールバックは古い定義のままです。ペインやレイアウトを変えたら `(clairn-ui/dev:restart-application)` を評価します。ウィンドウの最初の大きさ（`:best-width` など）はプログラムを起動し直したときに使われます。

**ファイルのダイアログが出ない**: XDG デスクトップポータルがない環境では、パスを入力するダイアログになります。テストでは `CLAIRN_FILE_DIALOG=builtin` で常にそうできます。
