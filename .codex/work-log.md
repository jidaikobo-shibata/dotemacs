# Work Log

## 2026-10-29

- 何をしたか: `sc/set-strings` の文字列入力に既存の `my/read-string-cancel-on-focus-out` を適用した。
- 理由: 検索・置換文字列の入力中にEmacs内の別ウィンドウへ移った場合、入力待ちを解除し、以前の設定文字列を維持するため。
- 検証: 入力確定時の保存とキャンセル時の設定維持をバッチ検証し、利用者による実機動作確認も完了した。
- 未完了事項: なし。別アプリへの切り替えによるキャンセルは対象外。
- 次にやるとよいこと: 通常運用で様子を見る。

## 2026-09-10

- 何をしたか: `focus-on-editable-buffers` に成功通知用の `foeb/buffer-killed-message` を追加し、変更済みバッファの確認で y を選び、実際に `kill-buffer` が成功した場合だけ通知するようにした。英語の既定値は `Buffer killed.`、個人設定側は「バッファを閉じました。」とした。
- なぜそうしたか: y で閉じた後に確認文がエコーエリアへ残る状態を解消し、n の「バッファを閉じませんでした。」と対になる結果通知を表示するため。
- 未完了の事項: なし。GUI Emacs 上で期待どおり動作することを確認済み。
- 次にやるとよいこと: 通常運用で表示時間や文言が気になった場合に、設定値だけを調整する。

- 何をしたか: 独立パッケージ `focus-on-editable-buffers` の利用者向け確認・通知・Anything不在エラーを `defcustom` にし、英語を既定値に戻した。トップ側の `inits/anything.init.el` では、その3項目に日本語を設定した。
- なぜそうしたか: 配布・再利用するEmacs Lispとしては英語を基本にしながら、個人環境では日本語の使用感を試せるよう、パッケージと利用者設定の責務を分けるため。
- 未完了の事項: Anythingの候補見出し `Buffers` / `Dired Buffers` はメッセージではないため、今回の設定項目化には含めていない。
- 次にやるとよいこと: 日本語の確認文とキャンセル通知を実運用で確認し、必要なら候補見出しも別途カスタマイズ可能にする。

- 何をしたか: `y-or-n-p-use-read-key` が有効な確認中だけ `read-key` の入力をフィルターし、`<muhenkan>` 系イベントを黙って読み捨てる処理を `inits/mozc.init.el` に追加した。既存の `query-replace-map` への `ignore` 割当だけでは `y-or-n-p` が不正回答として扱うことを Emacs 30.2 の実装で確認し、前回の「別イベント名で届いている可能性が高い」という推測を訂正した。
- なぜそうしたか: `Buffer modified; kill anyway?` で `<muhenkan>` を押した際に質問が `Please answer y or n.` へ変わる認知負荷をなくしつつ、確認のモーダル性、y/n、C-g、通常バッファでの Mozc 操作を維持するため。
- 未完了の事項: なし。GUI Emacs 上で、変更済みバッファを閉じる確認中に実機の `<muhenkan>` が期待どおり無視されることを確認済み。
- 次にやるとよいこと: 他の `y-or-n-p` 系確認でも同じ挙動になるため、通常運用で問題がないか継続して見る。

- 何をしたか: `inits/minibuffer-focus.init.el` に、対象とするミニバッファ入力中に別ウィンドウが選択されたら `abort-recursive-edit` で入力をキャンセルする、opt-in の共通機構を追加した。M-s-j は専用の `my/goto-line-cancel-on-focus-out` を通すようにし、`web-authoring-set.el` の `read-string` / `read-number` による対話入力にも適用した。
- なぜそうしたか: ミニバッファから別の作業へ移った際に待受を残さず、Anything で使っている「離れたらキャンセル」に操作感を合わせるため。ただし補完候補のクリック等を壊さないよう、すべてのミニバッファには適用していない。
- 未完了の事項: GUI Emacs 上で、M-s-j、M-s-t、任意タグ、URL、input type、ruby、ブラケットの各プロンプト中にマウスまたはキー操作で別ウィンドウへ移った場合の実機確認は未実施。
- 次にやるとよいこと: Emacs を再起動または設定を再読み込みし、各プロンプトが別ウィンドウ選択で消え、元バッファに途中の編集が残らないことを確認する。

## 2026-06-12

- 何をしたか: `Buffer modified; kill anyway? (y or n)` のような `y-or-n-p` 系プロンプト中に `<muhenkan>` を押すと `please answer y or n.` が出る件を確認した。これは Quit ではなく、`y-or-n-p-map` に登録済みの `<muhenkan>` 系イベント名とは別のイベントとして届き、無効入力扱いになっている可能性が高いと判断した。
- なぜそうしたか: 作業が中断される症状ではなく、認知負荷はあるが実害は小さいため。イベント名を追加調査して `my/muhenkan-keys` を増やすと、環境依存の分岐が増えて保守負荷も上がるため。
- 未完了の事項: 実際に `y-or-n-p` 中の `<muhenkan>` がどのイベント名で届いているかは未調査。
- 次にやるとよいこと: 頻繁に気になるようになったら `read-key` 等で実イベント名を確認し、必要最小限で `my/muhenkan-keys` に追加する。現時点では修正せず様子見する。

- 何をしたか: `inits/mozc.init.el` の `my/muhenkan-command` で、`minibufferp` に加えて `active-minibuffer-window` も確認するようにした。ミニバッファがアクティブな間は、キー処理時の current buffer が通常バッファ側に見えても `<muhenkan>` を無視する。
- なぜそうしたか: `web-authoring-set.el` の `table-intaractive` は `read-string` のミニバッファプロンプトだが、そこで `<muhenkan>` が Quit してしまうケースがあり、現在バッファだけを見る判定ではミニバッファ中と判断できない可能性があるため。
- 未完了の事項: GUI 実機で `C-c h t` または `s-M-t` の table 対話プロンプト中に `<muhenkan>` が Quit せず無視されるかは未確認。
- 次にやるとよいこと: Emacs で `inits/mozc.init.el` を再読み込みするか再起動し、table 対話プロンプト中に `<muhenkan>` を押して確認する。まだ Quit する場合は、実際のキーイベントが `<escape>` として届いていないかを確認する。

- 何をしたか: `inits/search-center.el` に名前付き検索置換プリセット `sc/presets` を追加し、「SC: 最初のtdをthに変更する」「SC: 連続する改行を減らす」を初期プリセットとして定義した。最初の `td` プリセットは Perl 互換正規表現で `<tr>` 直後の空白・タブ・改行を許容して保持する。プリセットは `sc/apply-preset-by-name` / `sc/select-preset` で `*search string*`、`*replace string*`、正規表現モードへ読み込むだけで、置換は実行しない。あわせて `anything-c-source-search-center-presets` を定義し、`inits/anything.init.el` の `my/anything-sources` に接続した。また、Anything 起動直後でも起動元バッファに正規表現モードが入るよう `anything-current-buffer` から `sc/target-buffer` を同期する処理を追加した。
- なぜそうしたか: よく使う検索置換セットを履歴とは別に名前付きで呼び出せるようにするため。実行前に検索・置換内容を自分で確認できるよう、プリセット選択時には一括置換を走らせない設計にした。
- 未完了の事項: GUI 実機で `C-;` から `Search Center Presets` が表示され、選択後に search-center の補助バッファと正規表現モードが期待どおりになるかは未確認。
- 次にやるとよいこと: 実運用で候補名や初期プリセットの表現が探しやすいか確認する。必要なら `sc/presets` に日常的な HTML 整形・置換セットを追加する。

- 何をしたか: `inits/anything.init.el` の `alist-anything-for-files` を `my/anything-sources`、`my-anything-for-files` を `my-anything-launcher` へリネームし、`C-;` / `M-s-<left>` / `M-s-<right>` の入口を総合ランチャーとして整理した。あわせて低頻度で忘れやすい `anything-c-source-coding-system` を総合ランチャーの source に追加した。
- なぜそうしたか: `C-;` を「したいこと全部」を探す入口に寄せる方針にするため。既存名はファイル用途に限定されており、今後 `search-center` の名前付きプリセットなど編集系 source を足すには実態と名前がずれていたため。
- 未完了の事項: `search-center` の名前付き検索置換プリセット source はまだ未実装。`C-^` の coding-system 専用入口は移行しやすいよう残している。
- 次にやるとよいこと: `search-center.el` に名前付きプリセット本体を追加し、Anything source として `my/anything-sources` へ接続する。

- 何をしたか: `inits/mozc.init.el` に `my/muhenkan-command` を追加し、`<muhenkan>` の global / `mozc-mode-map` / `anything-map` 束縛を `my/deactivate-input-method-command` から新コマンドへ差し替えた。新コマンドはミニバッファ中なら何もせず、通常バッファでは従来どおり `my/deactivate-input-method-command` を呼ぶ。
- なぜそうしたか: `remove-html-tags` や `put-php-opener-closer` の `interactive` プロンプト中に `<muhenkan>` が Quit へ流れる問題を、個別関数ではなく Mozc / muhenkan キーの入口で抑えるため。実際の Mozc OFF 処理と、キー入力コンテキストごとの振る舞いを分離するため。
- 未完了の事項: GUI 実機で `remove-html-tags`、`put-php-opener-closer`、Anything プロンプト中に `<muhenkan>` が Quit せず無視されるかは未確認。
- 次にやるとよいこと: Emacs を再読み込みまたは再起動して、該当プロンプト中の `<muhenkan>` を確認する。まだ Quit する場合は、実際のキーイベントが `<muhenkan>` ではなく `<escape>` 等として届いていないかを `C-h k` や一時的な `read-event` で確認する。

## 2026-04-08

- 何をしたか: `inits/mozc.init.el` から、旧来の `isearch` 直結コード（`my/isearch-resync-input-method`、`isearch-use-input-method`、`isearch` 中 `<henkan>/<muhenkan>` 制御）を削除し、`C-s <henkan>` の橋渡しは `search-center.el` 側の責務だと明示した。あわせてミニバッファ各種 map では `<muhenkan>` を `ignore` にして、終了確認などで英数キーのつもりで押したときに `Quit` にならないようにした。
- なぜそうしたか: 現在は `isearch + Mozc` を直接成立させる設計ではなく、`search-center` へ橋渡しする粗結合構成に変わっており、`mozc.init.el` に旧 `isearch` 救済コードを残す意味が薄くなっていたため。また、ミニバッファ中の `<muhenkan>` が予期せず `Quit` を起こすのはストレスが大きいため。
- 未完了の事項: `my/deactivate-input-method-command` の直接状態操作（`current-input-method` などの `setq`）は今回そのまま残している。通常バッファ・Anything・ミニバッファでの `<muhenkan>` の最終方針は、しばらく運用してから再評価してよい。
- 次にやるとよいこと: `s-q` の終了確認ミニバッファで `<muhenkan>` が無害化されたか確認する。あわせて通常バッファでの `<henkan>` / `<muhenkan>` 操作感が従来どおりか軽く見る。

- 何をしたか: `C-s <henkan>` の日本語検索は `isearch` を直接日本語対応させるのではなく、`search-center.el` 側へ寄せる方針に切り替えた。`search-center.el` に `sc/is-use-mozc-search-bridge`、`sc/bridge-isearch-to-mozc-search`、`sc/set-search-string` などを追加し、`C-s <henkan>` で `isearch` を中断して `Mozc search:` に入り、確定文字列を `sc/search-str-buffer` と `sc/previous-searched-str` に格納してから `sc/search-replace "next"` を1回実行する流れにした。`Mozc search:` 中の `<muhenkan>` はキャンセル扱いにして、元の `isearch` へ戻す経路も追加した。あわせて `mozc.init.el` から `my-mozc-isearch` の読込を外し、`search-center` ブリッジ使用時は旧 `<henkan>` 直結設定をスキップするようにした。
- なぜそうしたか: 既存の `s-g` / `s-G` による next/prev は `search-center.el` が担っており、そこを別実装に分散させるより、Mozc 側は検索語を `search-center` へ渡す入口だけに絞る方が運用に合っていて安全だから。
- 未完了の事項: GUI 実機で `C-s <henkan>` -> `Mozc search:` -> 日本語確定 -> 初回前方検索 -> `s-g` / `s-G` 巡回、そして `<muhenkan>` による `isearch` 復帰がまだ未確認。
- 次にやるとよいこと: Emacs を再起動し、まず `C-s <henkan>` 後に `Mozc search:` が出ること、確定文字列で1回検索が走ること、`s-g` / `s-G` がそのまま効くこと、`<muhenkan>` で `isearch` に戻れることを順に確認する。

## 2026-04-09

- 何をしたか: `search-center.el` の ToDo コメントを見直し、`foreign-regexp` / `smartrep` の古いメモを外して、「複数ファイル検索置換」「複数セット検索置換」は当面 `search-center` の守備範囲に広げない、という判断をコメントに反映した。
- なぜそうしたか: 前者は Emacs 標準の Dired / query-replace 系で十分実現でき、後者も既存の外部スクリプトで概ね実現できているため。`search-center.el` 自体は単一セットの対話検索・置換と履歴に責務を絞る方が保守しやすいため。
- 未完了の事項: 将来「やはり `search-center` に入れたい」となった場合、別の対話 UI 層を設けるか、既存機能への案内コメントを充実させるかの再検討余地はある。
- 次にやるとよいこと: 当面は現状維持で運用し、`search-center` は単一セット検索・置換の快適さを磨く方向を優先する。

- 何をしたか: `inits/mozc.init.el` の `<muhenkan>` 無害化まわりをリファクタした。`my/muhenkan-key->kbd` と `my/define-muhenkan-keys` を追加して、ミニバッファ系 map、`isearch-mode-map`、`query-replace-map`、`y-or-n-p-map` への同種の束縛処理を一箇所のヘルパー経由にまとめた。あわせて、通常バッファ・ミニバッファ・isearch で方針がどう違うかをコメントで明記した。
- なぜそうしたか: `<muhenkan>` 無害化の実装が複数箇所に散っており、キー候補の列挙と `define-key` の重複が増えてきたため。動作を変えずに意図を読みやすくし、今後の調整箇所を減らすため。
- 未完了の事項: `my/deactivate-input-method-command` 本体の強い fallback は今回触っていない。`<henkan>` 側の通常運用も将来見直す余地はある。
- 次にやるとよいこと: しばらく運用して、`s-q`、`s-w`、`C-s` 中の `<muhenkan>` が安定して無害化されることを確認する。問題がなければ、このブロックは当面固定でよい。

- 何をしたか: `search-center.el` に検索置換履歴の初期実装を追加した。履歴1件は「検索文字列・置換文字列・正規表現モード」の組として保持し、`sc/history` と `sc/history-index` で管理する。`sc/search-replace` と `sc/replace-all` の入口で履歴を保存し、`s-p` / `s-P` で古い履歴・新しい履歴を `*search string*` / `*replace string*` と regexp モードへ反映する関数を追加した。
- なぜそうしたか: 検索バッファと置換バッファをセットで扱う現在の `search-center` の設計に対し、「前に使った検索置換の組へ戻る」操作を自然に載せるため。まずは安全に、履歴を選んだだけでは検索を実行せず、バッファ反映だけを行う方針にした。
- 未完了の事項: 実機で `s-g` / `s-l` 実行後に履歴が適切に積まれるか、`s-p` / `s-P` で期待通り前後に辿れるかは未確認。空の置換文字列や正規表現 `^$` のようなケースで表示が直感的かも未確認。
- 次にやるとよいこと: 実際に異なる検索置換を2〜3組作って `s-p` / `s-P` を試し、重複保存の抑止、regexp モードの復元、helper buffer への反映が期待通りかを見る。

- 何をしたか: `C-s` の `isearch` 中に `I-search [[Mozc]]:` と表示されるのに日本語入力できない件を調査し、`current-input-method="japanese-mozc"` / `mozc-mode=t` に対して `input-method-function=nil` になる半壊状態を確認した。対策として `inits/mozc.init.el` に `my/isearch-resync-input-method` を追加し、`isearch-mode-hook` で Mozc 表示だけ残って実体が欠けている場合に入力メソッドを再同期するようにした。あわせて `.gitignore` に `*.elc` と `session.*` を追加した。
- 何をしたか: `isearch` 中の Mozc 日本語入力は既存の `activate-input-method` 連携だけでは安定しないと判断し、`elisp/my-mozc-isearch.el` を新規追加した。`<henkan>` で `isearch` 本体へ IME を直接載せる代わりに、一時的にミニバッファで Mozc 入力し、確定文字列を `isearch-yank-string` で検索文字列へ戻す方針に切り替えた。`inits/mozc.init.el` からは新ファイルを `require` するだけに留めた。
- 何をしたか: `my-mozc-isearch` が読まれていても `inits/mozc.init.el` 側の既存 `isearch` 設定が `<henkan>` と `isearch-use-input-method` を上書きしていたため、`featurep 'my-mozc-isearch` のときは従来の `isearch` 直結設定をスキップする分岐を追加した。
- 何をしたか: `inits/modes.init.el` で `php-mode` / `html-mode` / `lisp-mode` / `emacs-lisp-mode` への `flycheck-mode` 自動有効化をコメントアウトし、実験的に手動有効化運用へ切り替えた旨のコメントを残した。
- なぜそうしたか: `.el` 編集中に `lexical-binding` 警告などのノイズが多く、今回の `mozc` 調査中の切り分けを阻害していたため。必要なら `M-x flycheck-mode` で個別に再有効化できる状態は維持するため。
- 未完了の事項: PHP や HTML 編集中に Flycheck が自動では動かなくなるため、必要時は手動有効化が必要。
- 次にやるとよいこと: しばらくこの運用でノイズが減るかを見る。必要なら後で `emacs-lisp-mode` だけ無効、他は自動有効に戻すなど、モード別に再調整する。
- なぜそうしたか: 新しい別ファイル方式を試しても `C-s <henkan>` が旧実装のまま動いており、`my-mozc-isearch` の実験経路に入れていなかったため。
- 未完了の事項: 分岐修正後の GUI 実機確認は未実施。`C-s <henkan>` で本当にミニバッファ prompt が出るか、Mozc 入力できるかは要確認。
- 次にやるとよいこと: Emacs を再起動して `C-s <henkan>` を試し、`Mozc search:` ミニバッファに入るかをまず確認する。入らないならキーイベント名の違い（`<henkan>` と `[henkan]`）を疑う。
- なぜそうしたか: 既存の `mozc.init.el` には通常時の Mozc 制御、`muhenkan` の独自回避、`isearch` 連携が混在しており、そこへさらに実験コードを重ねると切り戻しと切り分けが難しくなるため。
- 未完了の事項: 新しい `my-mozc-isearch.el` の実機確認は未実施。`C-s` -> `<henkan>` -> ミニバッファ入力 -> `isearch` 復帰の体感、`DEL`、`C-s` 続行、`C-g` 中断の自然さは要確認。
- 次にやるとよいこと: GUI Emacs で新方式を試し、少なくとも `C-s` / `<henkan>` / 日本語確定 / `DEL` / `C-s` / `<muhenkan>` が破綻しないかを見る。必要なら trigger key や prompt 文言を微調整する。
- なぜそうしたか: `my/deactivate-input-method-command` は過去の試行錯誤の結果で変更影響が読みにくいため、そこには触れず、症状が出る `isearch` 開始時だけ局所的に整合を取り直す方が安全だと判断したため。
- 未完了の事項: GUI 実運用で `C-s` 開始直後、`<henkan>` 後、`<muhenkan>` 後の各ケースで Mozc 入力が安定するかは未確認。`my/deactivate-input-method-command` 自体が状態不整合の起点かどうかも未確定。
- 次にやるとよいこと: 実際に `C-s` で `I-search [[Mozc]]:` になったケースを数回試し、以前のような `input-method-function=nil` の再発があるかを確認する。再発するなら `activate-input-method` / `deactivate-input-method` / `my/deactivate-input-method-command` 周辺のログを追加して壊れる経路をさらに絞る。

## 2026-03-04

- 何をしたか: このプロジェクトの主たる目的を記録した。対象は `init.el`、`inits/`、`themes/`、`elisp/dired-explorer/`、`elisp/focus-on-editable-buffers/` の改善。
- なぜそうしたか: 今後の作業で優先対象を明確にし、判断基準をぶらさないため。
- 未完了の事項: 各対象ディレクトリ・ファイルごとの具体的な改善方針、優先順位、完了条件は未整理。
- 次にやるとよいこと: 各対象について、現状の課題、改善したい点、優先順位を簡潔に追記する。

- 何をしたか: `inits/` 配下を静的レビューし、目立つ不具合、バグ候補、セキュリティ上の懸念を確認した。
- なぜそうしたか: 初期化処理は起動時に広く影響し、シェル実行やファイル保存フックの不備が使い勝手や安全性に直結するため。
- 主な指摘:
  - `auto-complete.init.el` の `git commit` 実行と `filer.init.el` の `msgfmt` 実行が `shell-command` の文字列連結になっており、空白やメタ文字を含むパスで壊れうる。場合によっては意図しないシェル解釈の余地がある。
  - `auto-complete.init.el` で辞書文字列を `re-search-forward` にそのまま入れており、正規表現メタ文字を含む文字列で誤判定や `invalid-regexp` の可能性がある。
  - `filer.init.el` の `.po` 保存後処理がグローバル `after-save-hook` で動いており、`msgfmt` 未導入時、TRAMP、特殊な保存経路で不安定になりやすい。
  - `log.el` は読み込まれると `isearch` 中の打鍵を平文で `~/Desktop/emacs-log.txt` に記録しうるため、機密情報を含む検索語の漏えいリスクがある。
  - `modes.init.el` の `flycheck` 用 `autoload` 記述はシンボル名とファイル名が不正確で、現状は `require` 済みのため顕在化しにくいが設定として壊れている。
- 未完了の事項: 上記の指摘は未修正。実行時の再現確認や、パッケージの存在条件を含むロード試験は未実施。
- 次にやるとよいこと: `shell-command` を `call-process` 系へ置換し、正規表現入力の `regexp-quote`、`.po` フックの限定、必要なら `log.el` の無効化または用途限定を進める。

- 何をしたか: `inits/log.el` を削除した。
- なぜそうしたか: 現状の `init.el` からは読み込まれておらず未使用で、読み込まれた場合は `isearch` 中の打鍵内容を平文ログに残すため、保守対象から外してリスクを減らす方が妥当だった。
- 未完了の事項: 同等の開発用ログが将来必要になった場合は、常時フックではなく明示的に有効化する形で再実装する。
- 次にやるとよいこと: 次は `auto-complete.init.el` と `filer.init.el` の `shell-command` 周りを安全なプロセス起動に置き換える。

- 何をしたか: `filer.init.el` の `.po` 保存後処理を、グローバル `after-save-hook` から `.po` バッファ限定のローカルフックへ変更し、`shell-command` を `process-file` に置き換えた。
- なぜそうしたか: 通常の保存処理へ不要に干渉しないようにしつつ、`msgfmt` 未導入時や TRAMP 上での不安定さ、シェル文字列連結のリスクを避けるため。
- 未完了の事項: `po-mode` 以外で `.po` を開く運用がある場合、そのケースでは自動コンパイルされない。
- 次にやるとよいこと: 必要なら `msgfmt` 失敗時の標準エラーを専用バッファに出すなど、失敗原因を見やすくする。

- 何をしたか: `auto-complete.init.el` で、辞書更新後の `git commit` を `shell-command` から `process-file` ベースへ置き換え、辞書内検索時に `regexp-quote` を追加した。
- なぜそうしたか: パス中の空白やシェルメタ文字でコマンドが壊れる問題を避けつつ、辞書文字列に正規表現メタ文字が含まれても誤判定や `invalid-regexp` が起きないようにするため。
- 未完了の事項: `git commit` 失敗時はメッセージ表示のみで、詳細な失敗理由の表示まではしていない。
- 次にやるとよいこと: 必要なら `git` 実行結果を専用バッファへ出すか、コミット要否を確認して空コミット相当の失敗を静かに扱う。

- 何をしたか: `modes.init.el` の `flycheck` 設定から、不整合な `autoload` 記述を削除した。
- なぜそうしたか: 直前で `require 'flycheck` しているため `autoload` は不要であり、かつ元の `autoload` はシンボル名とライブラリ名が不正確で、将来の整理時に不具合の原因になりうるため。
- 未完了の事項: `flycheck` 自体の読み込み失敗時の代替動作までは追加していない。
- 次にやるとよいこと: 必要なら `require` を `require ... nil t` にして、未導入環境でも起動を止めにくくするか検討する。

- 何をしたか: `modes.init.el` の `flycheck` を起動時必須ロードから外し、導入済みのときだけ有効化するヘルパー経由のフックへ変更した。
- なぜそうしたか: `flycheck` 未導入環境でも起動を止めず、導入済み環境では従来どおり対象モードで有効になるようにするため。
- 未完了の事項: `flycheck` が未導入のときは、当然ながらエラーチェック機能は無効のままになる。
- 次にやるとよいこと: 必要なら未導入時に一度だけ通知するか、`package-selected-packages` との整合を見直す。

- 何をしたか: `search-center.el` で、検索文字列が空文字列のときは未設定扱いにするよう変更し、`string-empty-p` のために `subr-x` を読み込むようにした。
- なぜそうしたか: `\"\"` を検索に渡すと、どこでも一致するような不安定な挙動になりやすいため。一方で、置換文字列の空は削除用途として有効なので、その挙動は維持するため。
- 未完了の事項: 空の検索バッファ時に前回の検索文字列へフォールバックする既存仕様は維持しているため、常に即エラーにしたい場合は追加調整が必要。
- 次にやるとよいこと: 次は `sc/target-buffer` をバッファ名文字列ではなくバッファオブジェクトで持つように整理すると、リネーム耐性が上がる。

- 何をしたか: `search-center.el` の `sc/target-buffer` をバッファ名文字列ではなくバッファオブジェクトで保持するよう変更し、参照時に `buffer-live-p` で生存確認するヘルパーを追加した。
- なぜそうしたか: バッファ名変更や同名バッファ発生時でも、検索対象の実体を取り違えにくくし、kill 済みバッファ参照で壊れにくくするため。
- 未完了の事項: `sc/target-window` 側は従来どおりなので、対象ウィンドウが消えた場合の扱いまでは今回変えていない。
- 次にやるとよいこと: 必要なら `sc/target-window` も `window-live-p` で補強し、`s-h` や `sc/quit-str-windows` の復帰先を安定させる。

- 何をしたか: `search-center.el` に `sc/select-target-window` を追加し、`sc/target-window` を直接 `select-window` していた箇所を `window-live-p` 付きの復帰処理へ置き換えた。
- なぜそうしたか: 対象ウィンドウが閉じられたあとでも、`s-h`、`sc/quit-str-windows`、検索、全置換が死んだウィンドウ参照で壊れにくくするため。
- 未完了の事項: 既存の「どのウィンドウを target とみなすか」の更新方針自体は変えていないため、より賢い復帰先選択まではしていない。
- 次にやるとよいこと: 必要なら常駐 idle timer の見直しや、`ignore-errors` の縮小でデバッグしやすさを上げる。

- 何をしたか: `sc/select-target-window` に `interactive` を追加し、`s-h` から呼べる対話コマンドにした。
- なぜそうしたか: `global-set-key` に割り当てた関数がコマンドでないと `Wrong type argument: commandp` で失敗するため。
- 未完了の事項: `s-h` 自体が現行運用でどの程度使われているかは未確認。
- 次にやるとよいこと: 実際に `s-h` を押して、対象ウィンドウが生きている場合と閉じた場合の両方を軽く確認する。

- 何をしたか: `sc/grep` で、無拡張子バッファ時の既定拡張子を `*` に変更し、空の検索語を弾き、無視ディレクトリを呼び出し中だけ有効なローカル設定にした。
- なぜそうしたか: `*.` のような分かりにくい初期値を避け、空検索による曖昧な実行を防ぎ、`grep-find-ignored-directories` へ一時的な設定が蓄積し続ける副作用を止めるため。
- 未完了の事項: `*grep*` バッファを毎回消すか確認する運用はそのまま残っている。
- 次にやるとよいこと: 必要なら次は `rgrep` 結果を検索ごとに別バッファ名へ分ける整理を検討する。

- 何をしたか: `rgrep` 前の `*grep*` 削除確認 advice をやめ、`rgrep` 後に検索語・対象ディレクトリ・拡張子を含むバッファ名へリネームするよう変更した。
- なぜそうしたか: 古い grep 結果を消さずに複数保持できるようにし、毎回の削除確認による操作の引っかかりをなくすため。
- 未完了の事項: バッファ名は簡潔さ優先で検索語を 30 文字までに切り詰めているため、長い検索語では末尾が省略される。
- 次にやるとよいこと: 実際に `sc/grep` を2回以上実行して、結果バッファが `*grep: ...*` として並ぶことを確認する。

- 何をしたか: `search-center.el` の `sc/replace-all` から `ignore-errors` を外した。
- なぜそうしたか: 無効な regexp や読み取り専用バッファなどで置換に失敗したとき、原因が見えるようにするため。
- 未完了の事項: エラーメッセージをより親切に整形する処理は追加していないため、失敗時は Emacs 標準のエラー表示になる。
- 次にやるとよいこと: 実際に不正な regexp を入れて一度失敗させ、原因が見えることを確認する。

- 何をしたか: `search-center.el` で、`sc/target-buffer` / `sc/target-window` のフォールバック先が `*search string*` / `*replace string*` にならないよう、補助バッファを除外して live な通常ウィンドウを探すようにした。また、`rgrep` 後のバッファ名変更 advice は `sc/grep` 実行中だけ有効にした。
- なぜそうしたか: 対象バッファや対象ウィンドウが消えたあとに、検索・置換処理が補助バッファ上で誤って動くのを防ぎ、`search-center` 以外から呼ばれた `rgrep` まで勝手にリネームしてしまう副作用を避けるため。
- 未完了の事項: 通常ウィンドウが1つも残っていない特殊な状態では `user-error` にしているため、そのときに新規ウィンドウを自動で選び直すような積極的な救済まではしていない。
- 次にやるとよいこと: `*search string*` 側で target を kill したあとに検索を実行し、補助バッファではなく別の通常バッファへ正しく復帰することと、通常の `M-x rgrep` では `*grep*` 名のまま動くことを確認する。

- 何をしたか: `search-center.el` のモードライン色同期を、`0.03` 秒ごとの `idle timer` 監視から、`search-center-re-mode` の切替時とウィンドウ/バッファ切替時のイベント駆動へ変更した。
- なぜそうしたか: 正規表現モードかどうかの見た目を維持しつつ、常時ポーリングによる無駄な負荷と、timer オブジェクト管理の分かりにくさを減らすため。
- 未完了の事項: 検索・置換ウィンドウを自動で閉じる側の `idle timer` は今回そのままなので、必要なら別途同じ方針でイベント駆動へ寄せられる。
- 次にやるとよいこと: 通常検索と正規表現検索を切り替えつつ、別バッファへ移動したときにモードライン色が追従することを確認する。

- 何をしたか: モードライン色同期の初期化時に、設定ファイル読込直後の `(sc/toggle-mode-line)` を呼ばないように戻した。
- なぜそうしたか: テーマ適用前の `mode-line` 色を「通常時の保存色」として拾ってしまい、その後に通常モードへ戻るたび灰色系の初期色へ戻る不具合を避けるため。
- 未完了の事項: テーマを後から切り替えた場合に、保存済みの通常色を再取得する仕組みまでは入れていない。
- 次にやるとよいこと: Emacs 起動後に通常時のモードライン色がテーマどおりのままで、正規表現モードの ON/OFF 時だけ色が切り替わることを確認する。

- 何をしたか: `load-theme` / `enable-theme` / `disable-theme` の後で、`search-center` が保持している通常時の `mode-line` 色キャッシュを破棄し、テーマ適用後の色を取り直すようにした。
- なぜそうしたか: `search-center` がテーマ適用前の色を先に記憶してしまうと、通常モードへ戻るたびにテーマの `mode-line` 色ではなく古い灰色系を再適用してしまうため。
- 未完了の事項: 今回は `search-center` 側で吸収したため、`init.el` の読込順自体は変更していない。
- 次にやるとよいこと: `jidaikobo-dark` 読込後に通常時の `mode-line` がテーマ色になり、テーマ切替後でも正規表現モードの ON/OFF が正しく追従することを確認する。

- 何をしたか: 検索・置換ウィンドウを自動で閉じる仕組みを、`0.03` 秒ごとの `idle timer` から、ウィンドウ選択や表示バッファが変わった時だけ判定するイベント駆動へ置き換えた。あわせて、片方の補助ウィンドウだけ残っている状態でも個別に安全に閉じるようにした。
- なぜそうしたか: 常時ポーリングをやめて負荷と追跡しにくさを減らしつつ、従来どおり「補助ウィンドウから離れたら閉じる」挙動を保つため。
- 未完了の事項: `sc/ignore-delete-window-hook` は元から実質未使用のまま残っているため、不要なら別途整理できる。
- 次にやるとよいこと: `s-f` で補助ウィンドウを開き、他ウィンドウへ移動した時にすぐ閉じることと、補助ウィンドウ上での編集中は閉じないことを確認する。

- 何をしたか: `search-center.el` から、参照されていない `sc/ignore-delete-window-hook` の定義と代入を削除した。
- なぜそうしたか: 使われていない状態変数を残すと、将来「削除抑止に効いている」と誤認しやすく、コード追跡のノイズになるため。
- 未完了の事項: 補助ウィンドウまわりには古い命名やコメントがまだ残っているため、必要なら次に軽いリネーム整理はできる。
- 次にやるとよいこと: 現状挙動に変化がないことを前提に、未使用変数や古いコメントを同じ粒度で少しずつ掃除していく。

- 何をしたか: `search-center.el` 内の表記ゆれと古いコメントを整理し、`regrex` / `wiondow` / `repalce` / `controll` / `corsor` などの typo と、`idle timer` 前提だった説明を現在の実装に合わせて直した。
- なぜそうしたか: 動作確認後の軽い保守として、コメントと実装の不一致や typo を減らし、あとで読み返した時の引っかかりを減らすため。
- 未完了の事項: 変数名や関数名そのものには古い綴りや命名方針の揺れがまだ残るが、今回は挙動影響を避けてコメント整理のみに留めた。
- 次にやるとよいこと: 必要なら次は、シンボル名の整理を互換性を崩さない範囲で段階的に進める。

- 何をしたか: `elisp/codex-pane.el` を新規追加し、上下2分割（上: 出力 / 下: 入力）で `C-c C-c` 送信できる最小の Codex 連携 UI を実装した。あわせて `init.el` に `(require 'codex-pane)` を追加して起動時に読み込むようにした。
- なぜそうしたか: 要望の「下で入力してキーバインド送信し、上に返答を表示する」をすぐ使える形で満たすため。`make-process` を使ってシェル経由を避け、引数注入リスクを下げつつ非同期で応答を表示できる構成にした。
- 未完了の事項: `codex-pane-cli-command` の実引数は環境ごとに異なる可能性があるため、必要に応じてユーザー環境の Codex CLI 仕様に合わせた調整が必要。
- 次にやるとよいこと: `M-x codex-pane-open` で起動し、`*codex-input*` で `C-c C-c` を押して実際に応答が `*codex-output*` に出るかを確認する。必要なら送信時にバッファ全体ではなくリージョン送信を追加する。

- 何をしたか: `codex-pane-open` の入力バッファ初期化を修正し、`text-mode` と `codex-pane-input-mode` を `*codex-input*` バッファに対して確実に有効化するようにした。
- なぜそうしたか: これまで `set-window-buffer` 後に current buffer が切り替わる前提で処理していたため、`C-c C-c` が入力バッファで未定義になることがあったため。
- 未完了の事項: 送信コマンド自体の CLI 引数最適化は未調整のまま。
- 次にやるとよいこと: `M-x codex-pane-open` 後、`*codex-input*` で `C-c C-c` を押して送信できることを実機で確認する。

- 何をしたか: `codex-pane--append-output` を更新し、出力追記後に `*codex-output*` を表示している全ウィンドウの `window-point` を末尾へ移動する自動スクロールを追加した。
- なぜそうしたか: 応答ストリームが伸びるたびに手動スクロールしなくても、上ペインが常に最新出力を追従できるようにするため。
- 未完了の事項: ユーザーが途中を読んでいるときも追従する挙動なので、「手動スクロール中は追従停止」の配慮は未実装。
- 次にやるとよいこと: 必要なら「下端付近にいる時だけ自動追従する」条件を追加し、閲覧中の意図しないジャンプを防ぐ。

- 何をしたか: 実験用に追加していた `elisp/codex-pane.el` を削除し、`init.el` から `(require 'codex-pane)` を除去した。
- なぜそうしたか: 実験終了に伴い、不要な読み込みと関連ファイルを残さないため。
- 未完了の事項: なし。
- 次にやるとよいこと: Emacs 再起動後に起動エラーが出ないことだけ確認する。

## 2026-03-05

- 何をしたか: 起動時の `anything-config.el` 警告を調査し、`elpa/anything-20170125.1710/anything-config.elc` が欠けていたため、`byte-compile-file` で `anything-config.elc` を生成した。`require 'anything-config` の再確認で、`letf` / `loop` 由来の警告が再現しないことを確認した。
- なぜそうしたか: 古い `anything` 実装自体は残っていても、`.el` 直読みを避けて `.elc` を使うことで、起動時のノイズを減らせるため。
- 未完了の事項: `anything` 本体が古いこと自体は未解決で、将来の Emacs 互換性リスクは残る。
- 次にやるとよいこと: 長期的には `helm` / `consult` への段階移行を検討する。

- 何をしたか: `emacs-mozc` の警告について、APT 上の版を確認し、Ubuntu noble では `2.28.4715.102+dfsg-2.2build7` が installed/candidate 同一であることを確認した。`inits/mozc.init.el` 側で `warning-minimum-level` や `byte-compile-warnings` の一時変更による抑制も試したが、起動時ログの `mozc.el` 警告には実効が薄いことを確認した。
- なぜそうしたか: まず設定側で安全に抑制できるかを見極め、システムファイル改変の必要性を判断するため。
- 未完了の事項: `inits/mozc.init.el` に警告抑制の試行コードが残っており、現状の解決手段（`.elc` 生成）には必須ではない。
- 次にやるとよいこと: `mozc.init.el` の抑制コードは、不要なら通常の `require` へ戻して簡素化する。

- 何をしたか: ユーザー実施の `sudo emacs --batch ... (byte-compile-file \"/usr/share/emacs/site-lisp/emacs-mozc/mozc.el\")` により、`mozc.el` の起動時 warning が消えることを確認した。
- なぜそうしたか: システム側 `mozc.el` がソース読込されることで出ていた obsolete 警告を、事前コンパイルで抑えるため。
- 未完了の事項: パッケージ更新時に `mozc.elc` が消える・再生成が必要になる可能性は残る（更新頻度は低い見込み）。
- 次にやるとよいこと: 更新後に警告が再発した場合は同じコマンドで再生成し、異常時は `mozc.elc` 削除でロールバックする。

- 何をしたか: `inits/` 全体を静的レビューし、バグ・無効コード・不安定要因を優先度付きで抽出した。重点確認は `modes.init.el`、`search-center.el`、`window.init.el`、`util.init.el`、`anything.init.el`。
- なぜそうしたか: 自作 elisp 改善を進めるにあたり、まず「起動停止や不安定化に直結する箇所」を先に特定して、修正順序を明確化するため。
- 主な指摘:
  - `modes.init.el` の `php-mode-hook` 内で `c-special-indent-hook` へ `add-hook` しており、ローカル指定なしのためバッファを開くたびに重複登録されうる。
  - `modes.init.el` の `unindent-closure` が `delete-char` で固定量を削除しており、条件次第で意図しない削除が起きる余地がある。
  - `search-center.el` で `sc/search` 実行中に `sc/move-region` を `defun` しており、都度のグローバル再定義で保守性が下がる。
  - `modes.init.el` / `window.init.el` / `util.init.el` / `anything.init.el` の `require` が強制で、依存欠落時に起動失敗しやすい（環境差に弱い）。
  - `window.init.el` の `0.03` 秒 idle timer 更新は常時負荷とチラつき要因になりうる。
  - `util.init.el` の `path:point` 保存形式は `:` を含むパス（例: TRAMP）で復元時に壊れうる。
- 未完了の事項: まだコード修正は未着手。レビュー結果のうち、どこまで互換性維持で直すか（特に `search-center` と `window` の挙動変更範囲）は未決定。
- 次にやるとよいこと: まず `modes.init.el` の hook 増殖と `unindent-closure` の安全化を先行し、次に依存 `require` を `require ... nil t` 系へ段階的に切り替える。

- 何をしたか: `modes.init.el` の最優先2件を修正した。`php-mode-hook` 内の `c-special-indent-hook` 追加をバッファローカル化（`add-hook ... nil t`）し、`unindent-closure` を「行頭空白のみ削除」する実装へ変更した。
- なぜそうしたか: `php-mode` バッファを開くたびの hook 増殖を防ぎ、`delete-char` による想定外削除（非空白文字や行境界の破壊）リスクを下げるため。
- 未完了の事項: `unindent-closure` の実挙動を実際の PHP closure 例で手動確認（インデント期待値との一致）は未実施。
- 次にやるとよいこと: 依存 `require` の段階的ソフト化（`php-mode` / `cursor-chg` / `google-translate` から）を進める。

- 何をしたか: 依存 `require` の段階的ソフト化を3箇所に適用した。`window.init.el` の `cursor-chg`、`util.init.el` の `google-translate`、`modes.init.el` の `php-mode` を `require ... nil t` 化し、未導入時は起動を止めないようにした。あわせて `google-translate` 実行時は未導入なら `user-error` を返すようにした。
- なぜそうしたか: パッケージ未導入・一時欠落・環境差がある場合でも Emacs の起動自体は継続させ、依存機能のみを限定的に無効化するため。
- 未完了の事項: `php-mode` 未導入時は `.php` の `auto-mode-alist` 追加を行わないため、代替モード（`php-ts-mode` など）への自動フォールバックは未実装。
- 次にやるとよいこと: 必要なら `.php` を `php-ts-mode` へフォールバックする条件分岐を追加し、未導入時の編集体験を維持する。

- 何をしたか: `search-center.el` の `sc/search-replace` 内で実行時にグローバル `defun` されていた `sc/move-region` を、`cl-labels` のローカル関数 `move-region` に置換した。あわせて `cl-lib` の `require` を追加した。
- なぜそうしたか: 検索実行のたびにグローバル関数を再定義する状態をやめ、挙動を保ったまま保守性と予測可能性を上げるため。
- 未完了の事項: `sc/search-replace` のローカル変数に未使用のものが残っており、byte-compile warning はまだ一部残る。
- 次にやるとよいこと: 未使用ローカル変数の整理（`beg` / `end` / `target-str` 等）を行って警告ノイズを減らす。

- 何をしたか: `search-center.el` の `foreign-regexp` 判定を `package-installed-p` ベースから `require ... nil t` ベースへ変更し、古い `search-center.elc` を再コンパイルして反映した。
- なぜそうしたか: パッケージ情報だけ存在して実体が無い環境で `require 'foreign-regexp` が失敗し、起動停止する不安定要因を避けるため。
- 未完了の事項: バッチ起動では次の停止要因として `editing.init.el` の `multiple-cursors` 強制 `require` が残っている。
- 次にやるとよいこと: `editing.init.el` の `multiple-cursors` も `require ... nil t` 化し、関連キーバインド定義を導入時だけ有効化する。

- 何をしたか: `editing.init.el` の `multiple-cursors` / `smartrep` をソフト `require` 化し、関連キーバインドは導入済み時のみ設定するように変更した。あわせて `web-beautify` もソフト `require` 化した。
- なぜそうしたか: 依存パッケージ欠落時に `editing.init.el` 読込で起動停止するのを防ぎ、機能単位で劣化運用できるようにするため。
- 未完了の事項: `multiple-cursors` 未導入時は該当キーバインド（`C-M-c` / `C-M-r` / `C-t` smartrep 系）は無効のまま。
- 次にやるとよいこと: 必要なら未導入時だけ一度通知する仕組みを追加する。

- 何をしたか: `filer.init.el` の `zlc` と `dired-async` をソフト `require` 化した。
- なぜそうしたか: 補助パッケージの未導入で Dired 初期化時に落ちないようにするため。
- 未完了の事項: `zlc` 未導入時はミニバッファ補完の操作感が変わる。
- 次にやるとよいこと: 必要なら標準の `fido-mode` / `icomplete` と併用する代替設定を検討する。

- 何をしたか: `anything.init.el` を `anything` 利用可能時のみ設定を実行する構造に変更し、`init.el` 側は任意モジュール読込用の `my/require-optional` を追加して `anything.init` / `ace-jump-mode.init` / `auto-complete.init` / `gtags.init` の読込を安全化した。
- なぜそうしたか: 任意パッケージ欠落で1モジュールが失敗しても Emacs 全体の起動を継続させるため。
- 未完了の事項: 任意モジュール内の実装不具合も `my/require-optional` で起動継続できる反面、見逃される可能性がある。
- 次にやるとよいこと: 開発時は `my-dev-mode-on` で必須モジュールだけ読み込む運用に加え、任意モジュールは個別にロードテストして問題を早期検知する。

- 何をしたか: `window.init.el` の `split-window` 用 `defadvice` を `advice-add` へ置換し、能動的な分割コマンド（`split-window-vertically` / `split-window-horizontally`）時に新規ウィンドウへフォーカスする実装へ更新した。さらに `hl-line` の `0.03` 秒 idle timer を廃止し、標準の `global-hl-line-mode` 有効化へ切り替えた。
- なぜそうしたか: 旧 advice 機構依存と常時ポーリングを減らし、将来互換性と安定性を上げるため。
- 未完了の事項: `global-hl-line` の見え方が従来の timer 駆動と微妙に異なる可能性はある。
- 次にやるとよいこと: 実運用でハイライトの追従感に違和感がないか軽く確認する。

- 何をしたか: `editing.init.el` の `indent-for-tab-command` / `align-regexp` に対する `defadvice` を `advice-add` の around 関数へ置換した。
- なぜそうしたか: 旧 `defadvice` 依存を減らし、将来の Emacs で壊れにくい実装へ寄せるため。
- 未完了の事項: 既存ロジックは維持しているため、挙動差は最小だが、端ケース（リージョン端の再配置など）は未実機確認。
- 次にやるとよいこと: `indent-for-tab-command` と `align-regexp` を普段の操作で1回ずつ実行し、期待どおりかを確認する。

- 何をしたか: `util.init.el` の「終了時バッファ履歴」保存形式を `path:point` テキストから Lisp データ（`((PATH . POINT) ...)`）へ変更し、読込側は新形式優先・旧形式フォールバック（後方互換）にした。保存前に履歴ディレクトリが無ければ作成する処理も追加した。
- なぜそうしたか: `:` を含むパス（TRAMP 等）で復元が壊れる問題を避けるため。
- 未完了の事項: 旧形式データを一度新形式で保存し直すまでは、起動時にフォールバック経路を通る。
- 次にやるとよいこと: 一度 Emacs を通常終了して `~/.emacs.d/histories/last-files` が Lisp 形式で更新されることを確認する。

- 何をしたか: `elisp/` 配下をレビューし、優先修正として `dired-explorer.el` の `shell-command-to-string` を `process-lines` ベースに置換した。`osascript` 呼び出しは引数分離（`on run argv`）へ変更し、パスの直接埋め込みをやめた。
- なぜそうしたか: パス文字列をシェル文字列連結していたため、クォート崩れやコマンド注入余地があったため。
- 未完了の事項: macOS 専用分岐のため、Darwin 実機で alias 解決が従来通りかは未確認。
- 次にやるとよいこと: macOS 環境で alias ファイルに対して `dired-mac-alias-path` が正しく実パスを返すか確認する。

- 何をしたか: `elisp/focus-on-editable-buffers/focus-on-editable-buffers.el` の `delete-window` 用 `defadvice` を `advice-add :after` へ置換した。
- なぜそうしたか: 旧 advice 機構依存を減らし、将来の Emacs 互換性を上げるため。
- 未完了の事項: `foeb/is-use-advice-delete-window` が `nil` のときは advice を追加しない既存仕様を維持している。
- 次にやるとよいこと: `foeb/is-use-advice-delete-window` を `t` にした運用で、ウィンドウ削除後の遷移先が期待通りか確認する。

- 何をしたか: `elisp/mozc-isearch.el` の `defadvice` 4箇所（`mozc-handle-event` / `mozc-send-key-event` / `mozc-mode` / `isearch-process-search-multibyte-characters`）を `advice-add` へ置換した。
- なぜそうしたか: 旧 advice 機構依存を解消し、同等挙動を保ったまま保守性と将来互換性を上げるため。
- 未完了の事項: 実機での日本語 isearch（mozc preedit を伴う入力）に対する手動回帰確認は未実施。
- 次にやるとよいこと: `isearch` 中に mozc で入力し、確定・削除・IME ON/OFF が従来通り動くかを確認する。

- 何をしたか: `mozc-isearch` は実運用で効いていない認識に合わせ、`inits/mozc.init.el` から `require 'mozc-isearch` と `mozc-isearch-setup` 呼び出しを削除した。
- なぜそうしたか: 効いていない補助レイヤーを外して isearch まわりの挙動を単純化し、切り分けしやすくするため。
- 未完了の事項: `elisp/mozc-isearch.el` ファイル自体は残っているが、設定上は未使用になった。
- 次にやるとよいこと: 必要なければ `elisp/mozc-isearch.el` の管理方針（残置/退避/削除）を決める。

- 何をしたか: `dired-explorer` のキーバインド挙動を確認し、現状は「modifier + alphabet」ではなく、`dired-explorer-mode` 有効時に素の `a-z0-9` が `dired-explorer-isearch` に割り当てられていることを確認した。加えて `inits/filer.init.el` で `dired-mode-hook` 時に `dired-explorer-mode` が自動有効化されていることを確認した。
- なぜそうしたか: 「デフォルトでは無害（通常キーを奪わない）」方針との整合を次回修正で取るため、現状の事実を明確化しておくため。
- 未完了の事項: キーバインドの方針変更（modifier 必須化、あるいは自動有効化の撤廃）は未着手。
- 次にやるとよいこと: 次回は `dired-explorer` 側を `M-a..` など modifier 前提へ変更するか、`filer.init.el` 側の自動有効化をやめて `:` で手動有効化するかを決めて実装する。

- 何をしたか: `muhenkan`（ENG）キー不安定の切り分けを行い、グローバル束縛が `my-confirm-and-deactivate-input-method` になっていることを確認した上で、`inits/mozc.init.el` の `<muhenkan>` 束縛を `deactivate-input-method` へ変更した（global / `mozc-mode-map` / `anything-map`）。
- なぜそうしたか: 独自関数経由での `mozc-handle-event` 呼び出しが状態依存で失敗しうるため、キー動作を単純化して安定させるため。
- 未完了の事項: `deactivate-input-method` はこの環境で `commandp` が `nil` のため、キーに直接割り当てると `Wrong type argument: commandp` が出ることが判明。
- 次にやるとよいこと: `interactive` ラッパーを介して `muhenkan` を再設定する。

- 何をしたか: `inits/mozc.init.el` に `my/deactivate-input-method-command`（`interactive` ラッパー）を追加し、`<muhenkan>` の global / `mozc-mode-map` / `anything-map` を同コマンドへ切り替えた。確認として `commandp` が `t`、キー束縛が同コマンドになっていることを確認した。
- なぜそうしたか: この環境では `deactivate-input-method` が関数としては存在するがコマンドではないため、キー実行時に落ちる問題を回避するため。
- 未完了の事項: 実GUI環境での体感確認（通常入力時・isearch時の `muhenkan`）は未実施。
- 次にやるとよいこと: 実運用で `muhenkan` が安定して英数モードへ戻るかを確認し、まだ不安定なら `henkan/muhenkan` のイベント名差分（`eisu-toggle` 等）を追加で拾う。

- 何をしたか: `elisp/dired-explorer/dired-explorer.el` をリファクタし、`lexical-binding` 有効化、検索トリガーキーの `defcustom` 化（`dired-explorer-isearch-trigger-keys`）、判定ヘルパー追加（`dired-explorer--trigger-char-p`）、`dired-explorer-do-isearch` の変数名整理と安全化（`regx` 未設定時の next/prev 抑止、`unread-command-events` は `cons` で追加）を行った。あわせて `dired-mac-alias-path` のカッコ不整合を修正し、`batch-byte-compile` が通ることを確認した。
- なぜそうしたか: 挙動を変えずに可読性と保守性を上げ、手修正時に混入した構文崩れを取り除いて、将来の調整（modifier 前提キー化など）を安全に進められる土台にするため。
- 未完了の事項: トリガーキーを runtime で変更した場合に既存キー定義を再生成する API は未実装。
- 次にやるとよいこと: 必要なら `dired-explorer-refresh-keymap` のような再適用関数を追加し、`customize` 変更を即時反映できるようにする。

- 何をしたか: `elisp/dired-explorer/dired-explorer.el` を追加リファクタし、(1) `dired-explorer-isearch-trigger-keys` の `defcustom` に `:set` を追加してキー変更時にキーマップを再生成するようにした、(2) 未使用だった `defvar`（`dired-explorer-mode` / `dired-explorer-mode-hook` / `dired-mode-old-local-map` / `dired-explorer-isearch-returnkey` / `dired-explorer-isearch-word`）を整理した、(3) isearch の直前入力状態をグローバル変数ではなくローカル変数 `last-word` で扱うようにした。
- なぜそうしたか: カスタマイズ反映の即時性を上げ、不要なグローバル状態を減らして副作用リスクを下げるため。
- 未完了の事項: `defcustom` の `:group` は現状 `dired` のままで、専用 `defgroup dired-explorer` は未作成。
- 次にやるとよいこと: 設定項目が増える見込みがある場合は `defgroup dired-explorer` を作り、`M-x customize-group` からの発見性を上げる。

- 何をしたか: `elisp/dired-explorer/dired-explorer.el` の文字コードを `EUC-JP` から `UTF-8` に変換し、1行目ヘッダへ `coding: utf-8` を明示した。
- なぜそうしたか: MELPA 上の description/commentary 表示で日本語が文字化けしていたため。
- 未完了の事項: MELPA 側の表示反映待ち（定期ビルド更新待ち）。
- 次にやるとよいこと: この変更を commit/push して、MELPA 更新後に https://melpa.org/#/dired-explorer で表示を再確認する。

- 何をしたか: `elisp/focus-on-editable-buffers` 配下を改善し、`focus-on-editable-buffers.el` と `anything-focus-on-editable-buffers.el` に `lexical-binding` ヘッダと `tested on Emacs 30.2` を追加。`focus-on-editable-buffers.el` は `add-to-list` のローカル変数利用を `push` + `nreverse` に置換し、`delete-window` advice 関数をトップレベル定義に整理。`anything-focus-on-editable-buffers.el` は `require 'anything` をソフト化し、未導入時は `user-error` を返すようにした。
- なぜそうしたか: `anything` 未導入環境でのロード失敗を防ぎつつ、古いヘッダ情報と byte-compile warning を減らすため。
- 未完了の事項: `anything` 系はパッケージ自体が古く、将来的には `helm`/`consult` 系への移行判断が必要。
- 次にやるとよいこと: 必要なら `anything-focus-on-editable-buffers.el` を optional モジュールとして明示し、通常起動経路からは切り離す。

- 何をしたか: `init.el` と `inits/util.init.el` を修正し、起動時の最後のバッファ復元で TRAMP 先が不達でも起動が止まらないようにした。具体的には `my-hist-restore-remote-files`（既定 nil）を追加し、リモート履歴は既定でスキップ、ローカル/リモートとも復元エラーは `condition-case` で握ってメッセージのみ出すようにした。あわせて `init.el` の `byte-compile-warnings` 全抑制（nil）を削除して、重要 warning の可視性を戻した。
- なぜそうしたか: 実際に init ロード時に TRAMP 接続失敗で起動が停止するケースがあり、復元処理は失敗しても起動継続すべきため。また warning 全抑制は不具合発見を遅らせるため。
- 未完了の事項: `my-hist-restore-remote-files` を `t` にした場合は接続状況に応じて起動遅延が再発する可能性がある。
- 次にやるとよいこと: リモート履歴復元を使いたい場合は「起動完了後の idle timer で非同期に復元」へ移行すると、起動体験を維持しやすい。

- 何をしたか: `init.el` に warning 運用を追加し、`byte-compile-warnings nil` の全面抑制ではなく `warning-suppress-types` で `bytecomp` のみ抑制する設定へ変更した。あわせて `my/byte-compile-user-elisp` を追加し、`~/.emacs.d/inits` と `~/.emacs.d/elisp` だけを再コンパイルできるようにした。
- なぜそうしたか: `anything` / `foreign-regexp` など第三者パッケージ由来の膨大な bytecomp 警告を日常起動から切り離しつつ、自作elispの品質確認は継続するため。
- 未完了の事項: 第三者パッケージの旧マクロ (`case` / `labels`) 自体は未修正のまま。
- 次にやるとよいこと: 必要時だけ `M-x my/byte-compile-user-elisp` を実行し、自作elispの warning を定期点検する。

- 何をしたか: `inits/fun-startup.init.el` を新規追加し、起動時 `*Messages*` に `Package cl is deprecated` が含まれる場合のみ、ランダムな英語メッセージを1つ表示する処理を追加した。`init.el` から `require 'fun-startup.init` で読み込むようにした。
- なぜそうしたか: 旧依存パッケージ由来の `cl` 警告は当面残るため、起動時の認知負荷を下げるため。
- 未完了の事項: `cl` deprecated warning 自体は抑制しておらず、表示文言を上書きして体感を改善する対応。
- 次にやるとよいこと: 必要ならメッセージ配列 `my/fun-startup-messages` を好みで追加・差し替えする。

- 何をしたか: `elisp/dired-explorer` をリリース整理し、`Version` を `0.7` に更新、`Change Log` に 0.7 項目を追記、ヘッダの `Package-Requires` を `((emacs "24.3"))` へ更新、互換表記を `tested on Emacs 30.2` に変更した。あわせてコメント英語を読みやすく整えた。`0.7` タグを作成して `origin` へ push した。
- なぜそうしたか: MELPA 掲載情報の整合性と可読性を上げ、今回のリファクタ結果を正式リリースとして固定するため。
- 未完了の事項: MELPA 側の反映は定期ビルド待ちでタイムラグがある。
- 次にやるとよいこと: MELPA 反映後に `https://melpa.org/#/dired-explorer` で表示（version/commentary）を確認する。

- 何をしたか: `elisp/focus-on-editable-buffers` 側で、ユーザー更新の `Version: 0.2` を含む修正をコミット・push した（Anything 依存の optional 化、ヘッダ更新、lexical-binding 追加、warning 低減を含む）。
- なぜそうしたか: 既存ワークフローを維持しながら、Anything 未導入環境で壊れない実装に寄せるため。
- 未完了の事項: `anything-focus-on-editable-buffers.el` の version ヘッダは `0.1` のまま。
- 次にやるとよいこと: 必要ならサブモジュール側 version も `0.2` へ揃える。

- 何をしたか: `inits/keyboard.init.el` に `my/revert-buffer-safe` を追加し、`<f5>` へ割り当てた。未保存変更があるときのみ確認し、実際にリロードしたときはミニバッファへ `Reverted buffer: ...` を表示するようにした。
- なぜそうしたか: `revert-buffer` の利用頻度増加に対して、安全性（誤破棄防止）と操作フィードバックを両立するため。
- 未完了の事項: なし。
- 次にやるとよいこと: 必要なら `revert-buffer-with-coding-system` など派生操作も同じキー運用に統一する。

- 何をしたか: `inits/mozc.init.el` にマウスイベントの明示バインドを追加し、`mozc-mode` 有効時でも `down/drag/mouse-1` と `double/triple click` の通常選択挙動を維持するようにした。実機で「全角入力有効中の単語ダブルクリック選択」が復旧したことを確認した。
- なぜそうしたか: Mozc 有効時だけマウス選択系の体感が劣化していたため。
- 未完了の事項: 他のボタン（middle/right）や環境固有マウスイベントまでは未調整。
- 次にやるとよいこと: 必要なら `mouse-2` / `mouse-3` 系の期待挙動も同様に明示化する。

- 何をしたか: `inits/editing.init.el` に `(setq-default indent-tabs-mode nil)` を追加して既定のインデントをスペースに変更し、`inits/modes.init.el` の `js-mode-hook` でも `(setq indent-tabs-mode nil)` へ変更して JS を含めてスペース寄せに統一した。
- なぜそうしたか: 既定をスペースにしたい要望があり、加えてモダンな JS の実運用（Prettier 既定など）でもスペースが主流なため。
- 未完了の事項: 既存バッファには自動反映されないため、必要ならバッファ再オープンまたは mode 再起動が必要。
- 次にやるとよいこと: プロジェクト単位でタブ運用が必要な場合は `.editorconfig` か `dir-locals.el` で局所上書きする。

- 何をしたか: `inits/mozc.init.el` に `my/activate-mozc-input-method-command` を追加し、`<henkan>` のグローバル束縛を同コマンドへ変更した。`activate-input-method` だけで Mozc が半端に有効化された場合は状態をクリアして再実行し、必要なら `mozc-mode 1` で補正する。あわせて `inits/search-center.el` の `sc/mozc-search-enable-input-method` は同コマンドを呼ぶ薄いラッパーに整理した。
- なぜそうしたか: カーソル色は Mozc ON 相当の赤のままでも、`current-input-method` / `input-method-function` / `mozc-mode` が OFF になり日本語入力できない状態が発生していたため。既に search-center 側にあった復旧ロジックを Mozc 初期化側へ集約し、通常の `<henkan>` でも同じ補正を使えるようにした。
- 未完了の事項: 実運用で、問題状態から `<henkan>` 単独で日本語入力へ復帰できるかの体感確認は未完了。
- 次にやるとよいこと: 再発時に `<henkan>` を押して復帰可否を確認する。まだ復帰しない場合は、`cursor-chg` のカーソル色同期と Mozc/LEIM 状態の観測ログを追加して、どの変数が食い違うかを再確認する。

- 何をしたか: `inits/web-authoring-set.el` の通常タグ付与を拡張し、選択範囲がない場合は現在の物理行を対象に、外側タグの置換、プレーンテキストのタグ付与、末尾 `<br>` / `<br />` の除去とタグ付与を行うようにした。インデント・末尾空白・本文内のカーソル相対位置は維持し、属性付き外側タグの属性は置換時に破棄する。片側タグや開始・終了タグ不一致など曖昧な行は変更せず `user-error` にした。
- なぜそうしたか: HTMLタグを付け直す際に、行を選択したり既存の外側タグを手作業で削除したりする操作を省くため。特殊処理を持つリンク・画像・リスト・表などの従来動作へ影響させないため、通常タグの分岐だけを対象にした。
- 未完了の事項: GUI上の実キー（`s-M-*`）による体感確認は未実施。既存コードが利用する旧 `cl` の `find` 依存は今回変更していない。
- 次にやるとよいこと: 実際のHTMLバッファで見出し変更、プレーン行、`<br>` 行、属性付き外側タグを `s-M-*` から操作し、カーソル位置を含めて使い勝手を確認する。

- 何をしたか: `inits/web-authoring-set.el` の `ul-li` / `ol-li` 変換前に共通の項目正規化を追加し、行頭のインデント、`・`、`-`、数字、数字＋ピリオドのリストマーカーと、行末の `<br>` / `<br />` を除去するようにした。裸の数字は後続空白がある場合だけマーカーとして扱い、`2026年度` のような本文は維持する。
- なぜそうしたか: 行頭記号や改行タグを含む原稿テキストを、前処理なしでそのまま `s-M-u` / `s-M-o` によりHTMLリストへ変換できるようにするため。
- 未完了の事項: GUI上の実原稿に対する操作感は未確認。
- 次にやるとよいこと: 実際の日本語原稿で `・`、ハイフン、番号付き、末尾 `<br>` の各形式を選択して変換結果を確認する。

- 何をしたか: 選択範囲なしで現在行を通常タグへ置換するとき、対象範囲の削除後に明示的に置換開始位置へ移動してからタグを挿入するよう修正した。現在行判定のインデントと末尾空白で全角スペースを認識し、`<b>...</b><br>` / `<u>...</u><br>` 形式の疑似見出しも外側タグと `br` をまとめて置換対象にした。
- なぜそうしたか: キャレットが行頭またはインデント内にある場合、保持した行頭インデントより前へタグが挿入され、空白がタグの末尾へ移動していたため。また、半角・全角スペースが混在する行では外側タグを曖昧と判定し、古いHTMLで使われる `b` / `u` と `br` の疑似見出しも直接変換できなかったため。
- 未完了の事項: なし。各キャレット位置、全角スペース混在、属性・内側タグを含む `b` / `u` 疑似見出しをテストした。
- 次にやるとよいこと: 実バッファで `        （議員Ｂ）<br>`、`       　<b>関西広域連合議会議員</b>`、`<u>文字列</u><br>` を行頭から見出しへ変換し、期待どおりになることを確認する。

- 何をしたか: `inits/` の軽い監査結果から、FTP資格情報処理を除く指摘を修正した。バックアップ・自動保存・ロックファイルを有効化して権限 `0700` の `.tmp/` 配下へ集約し、junkファイルも `.tmp/junk/` へ移した。管理対象4ディレクトリ直下の30日超の通常ファイルだけを起動後idle時に削除するガベージコレクションを追加した。ほか、`web-authoring-set.el` の旧 `find` を `cl-find` へ移行、表変換ヘルパーをトップレベル関数化、ルビ除去正規表現を修正、Auto Complete の `defadvice` を `advice-add` へ移行、パス表示のformat文字列を安全化、シェル扱いするドットファイルを既知のシェル設定へ限定、PHPマニュアル言語を `ja` に更新した。
- なぜそうしたか: 暗黙依存や旧API、実動作不良、広すぎるファイルモード関連付けを解消し、異常終了・多重編集時のデータ保護を戻すため。また、一時ファイルの用途別整理と、安全に限定した自動清掃を両立するため。FTP資格情報処理は利用縮小中との判断により現状維持とした。
- 未完了の事項: 新しい保存・ガベージコレクション設定は次回Emacs起動後に実運用へ反映される。Auto Complete adviceの実際の補完操作と、各種ドットファイルの自動モード選択はGUI上では未確認。
- 次にやるとよいこと: Emacs再起動後に `.tmp/backups/`、`.tmp/auto-save/`、`.tmp/auto-save-list/`、`.tmp/junk/` が生成されることを確認し、Auto Complete確定時に余分な改行が入らないことを確認する。

- 何をしたか: `inits/search-center.el` の検索専用ミニバッファ設定で、現在のローカルキーマップを複製してから `<muhenkan>` などの専用キーを割り当てるようにした。
- なぜそうしたか: `local-set-key` が共有の `minibuffer-local-map` を直接変更し、HTMLタグ削除など通常のミニバッファでも `<muhenkan>` が検索中断コマンドとして動作していたため。
- 未完了の事項: なし。`M-s-r` のプロンプトで `<muhenkan>` を押してもプロンプトが維持されることを実機確認済み。
- 次にやるとよいこと: なし。

- 何をしたか: `inits/filer.init.el` に `my/find-file-dwim` を追加し、`C-x C-f` へ割り当てた。通常のパスは従来の `find-file-at-point` 相当へ委譲し、HTTP(S) URLはURL接頭辞ごとにセッション内で記憶したローカルルートへ変換して開く。初回の `URL root:` には、ファイル風URLなら親ディレクトリ、ディレクトリURLならURL自体を初期値として入れ、対応するローカルルートを尋ねる。複数の登録には最長接頭辞一致を使う。`C-u C-x C-f` で対応先を選び直せるようにし、ディレクトリURLでは `index.html` / `index.htm` を補完する。
- なぜそうしたか: Dockerで配信中の大量のHTMLをChromeで確認し、コピーしたURLから対応するローカルファイルを普段のファイルオープン操作で直接編集できるようにするため。クエリとフラグメントを除去し、パーセントデコード後の `..` とローカルルート外への解決を拒否して安全性も確保した。
- 未完了の事項: なし。GUI上で実URLを使う一連の操作が快適に動作することを確認済み。
- 次にやるとよいこと: なし。

- 何をしたか: `inits/editing.init.el` に `my/normalize-region-line-breaks` を追加し、`s-/` と `<s-kp-divide>` をこのコマンドへ割り当てた。空行も行頭 `- ` もない選択範囲は従来の `join-multi-lines-to-one` へ委譲し、構造を含む場合は連続する空行を1つへ縮約し、箇条書き項目の直前の改行を維持しつつ、それ以外の折り返しを連結するようにした。
- なぜそうしたか: `join-multi-lines-to-one` の「必ず1行にする」という名前と役割を変えず、文章の段落と箇条書き構造を保った整形を同じキー操作で利用できるようにするため。
- 未完了の事項: GUI上の実原稿による操作感の確認は未実施。
- 次にやるとよいこと: 実際の文章を選択して `s-/` を実行し、段落間の空行と箇条書きの区切りが意図どおりになることを確認する。

- 何をしたか: `inits/tramp.init.el` の誤ったバックアップ除外設定を、リモートファイルを明示的に拒否する `backup-enable-predicate` へ置き換えた。あわせて `remote-file-name-inhibit-locks` を有効にし、TRAMPの自動保存先をローカルの `.tmp/auto-save/` へ明示した。
- なぜそうしたか: `backup-directory-alist` でTRAMPパターンの保存先を `nil` にするとバックアップ禁止ではなく元ディレクトリへの保存となり、リモートサーバへ `foo.txt~` が作られ得たため。バックアップ、ロックファイル、自動保存のいずれもリモート側へ余計なファイルを生成しないようにするため。
- 未完了の事項: 既にリモートサーバ上へ生成されたバックアップファイルやロックファイルの調査・削除は行っていない。現在開いているTRAMPバッファには、Emacs再起動またはファイルの開き直しまでバックアップ除外判定が反映されない可能性がある。
- 次にやるとよいこと: Emacsを再起動し、TRAMPファイルを開いて保存した際にリモート側へ `~` バックアップや `.#` ロックファイルが生成されないことを確認する。既存ファイルを削除する場合は対象パスを確認してから個別に行う。

- 何をしたか: `inits/editing.init.el` から、ファイル名とロケールの文字コードをmacOS HFS向けの `utf-8-hfs` に固定する設定を削除した。Ubuntu標準の `utf-8-unix` によって、NFCの日本語ファイル名をそのまま解決できるようにした。
- なぜそうしたか: `utf-8-hfs` が濁点を結合文字へ分解し、Linux上にNFCで存在する `こごみネット` を、存在しないNFDの `こごみネット` として開いて空の新規バッファを作っていたため。本文を明示的にNFC正規化する `normalize-chars` の機能には影響させない。
- 未完了の事項: 動作中のEmacsには古い文字コード設定と、存在しないNFDパスを参照する空バッファが残っている。空バッファは保存しておらず、ディスク上の実ファイルも変更していない。
- 次にやるとよいこと: 空の対象バッファを保存せず閉じてEmacsを再起動し、NFC名の実ファイルを開き直す。

- 何をしたか: `my/normalize-region-line-breaks` に、選択範囲の全行が同じ深さの `>` 引用である場合だけ引用記号を維持して整形する分岐を追加した。折り返し行は連結し、引用内の空行と箇条書きは既存の正規化規則に沿って残す。引用行の先頭インデントは選択範囲内に限って除去する。
- なぜそうしたか: 引用文を1行へ整形した際に引用記号まで消える問題を解消し、通常文や引用と通常文が混在する選択範囲の従来動作を維持するため。
- 未完了の事項: GUIでの実キー操作による確認は未実施。コミット・push は未実施。
- 次にやるとよいこと: Emacsへ変更を読み込ませ、実際の引用文で `s-/` を確認する。問題がなければコミットする。
## 2026-09-25 ファイル名補完の重複を修正

- 何をしたか: `inits/filer.init.el` で `zlc-select-nth` を上書きし、候補の共通部分を `face` 属性から取得するようにした。
- なぜそうしたか: 現在の Emacs 30.2 のファイル名候補では `completion--unquoted` 属性が `face` より前に付くため、zlc 0.0.5 が `~/.co` に `.codex/` 全体を追記していた。
- 未完了の事項: いつから属性の並びが変わったかは未特定。利用者が実際の操作で修正を確認済み。
- 次にやるとよいこと: 他の補完候補で同様の問題が出た場合は、その候補の文字列属性を調べる。

## 2026-09-26 引用文の行頭を段階的に除去

- 何をしたか: `s-[` と `s-{` に、行頭のスペース・タブがあればすべて除去し、空白がなく `>` で始まる場合は `>` だけを1文字除去するコマンドを割り当てた。選択範囲の各行、選択なしなら現在行を処理する。選択末尾が次行の先頭ならその行は対象外とする。
- なぜそうしたか: メールの引用文から空白と引用記号を段階的に取り除くため。
- 検証: Emacsバッチで括弧整合性と5件の動作確認を実施し、すべて成功。利用者からも良好との回答を得た。
- 未完了の事項: なし。
- 次にやるとよいこと: 通常利用で操作感を確認する。

## 2026-10-02 TRAMPの既定方式をsshからscpへ変更

- 何をしたか: `inits/tramp.init.el` の `tramp-default-method` を `ssh` から `scp` に変更した。Anythingの「SSH hosts」はこの変数から候補を生成するため、Anything側の変更は不要だった。
- なぜそうしたか: Diredへのドラッグ＆ドロップによるアップロードがssh方式では重く、scp方式で試したところ利用者が大幅な体感速度の改善を確認したため。Emacs 30.2 / TRAMP 2.7.3.30.2では、scp方式はSSHで接続し、標準の10 KiBを超えるファイルを外部scpで転送する。速度は計測していないため、改善理由は転送方式の違いによるものと推定している。
- 経緯: 2025-08-23のコミット `495e90f` でscpからsshへ変更していたが、理由は記録されていなかった。今回、既定を変更しても既存Dired・ブックマーク・最近使ったファイルの `/ssh:` パスは変わらないことを確認し、Anythingの「SSH hosts」から `/scp:` を開き直して比較した。
- 検証: 利用者がscp方式でドラッグ＆ドロップによるアップロードとサーバー上のファイル編集を確認し、編集の使用感はssh方式と変わらないと報告した。設定変更の括弧整合性と `git diff --check` も確認済み。
- 未完了の事項: ssh方式のDiredへのドロップ時に一度 `wrong-type-argument window-valid-p` エラーが出たが、デバッグ有効化後は再現せず原因は未特定。他の接続先でのscp方式の確認と、厳密な速度計測は未実施。
- 次にやるとよいこと: scp方式で通常利用を続け、特定の接続先で問題が出た場合はその接続先だけ `/ssh:` で開く。ドロップ時のエラーが再発した場合はバックトレースを取得する。

## 2026-10-02 インデントの段階的な減少とメール引用の両立

- 何をしたか: `s-[` / `s-{` の処理を、通常文とコードでは従来の `indent-rigidly-left-to-tab-stop` へ委譲するよう変更した。対象の非空行がすべてメール引用の場合だけ、最初の操作で `>` の前の空白を除去し、次の操作で先頭の `>` を1文字除去する。引用と通常文が混在する場合は通常の一段ずつの処理にする。
- なぜそうしたか: コードの階層を保って一段ずつインデントを減らしつつ、メール引用の空白と記号を段階的に除去するため。
- 検証: Emacsバッチで括弧整合性と7件の動作確認を実施し、すべて成功。
- 未完了の事項: なし。利用者が期待どおりと確認済み。
- 次にやるとよいこと: 通常利用を続け、例外的な引用形式が見つかったら動作を確認する。

## 2026-10-02 .htaccess のコメント記号設定

- 何をしたか: `inits/modes.init.el` で組み込みの `generic-x` を読み込み、`.htaccess` を `apache-conf-generic-mode` で開くよう設定した。
- なぜそうしたか: `.htaccess` のコメント操作で Apache 設定の記号 `#` を使えるようにするため。
- 検証: Emacsバッチで括弧整合性、`.htaccess` のモード自動判定、`comment-start` と実際のコメント挿入を確認。
- 検証: 利用者が実際の動作を確認済み。
- 未完了の事項: なし。
- 次にやるとよいこと: なし。

## 2026-10-03 Ubuntu / macOS共有設定の分離

- 何をしたか: Emacs 30.2向けのsettings/platformモジュールを追加。Git管理外local/settings.elを初期化前、local/overrides.elを最後に読む。macOSの設定例・個人キー例、README移行手順、隔離ロードの回帰テストを追加。フォントの存在確認とGUIフレーム対応、OS別修飾キー、Mozcの依存検出、メモ保存先と削除方針の分離を実装。外部メモ保存先は自動削除しない。Dired/Anythingの追加コードとrainbow-modeの欠如を許容し、不正履歴の構造を検証するようにした。
- なぜそうしたか: pullによる更新で個人設定が失われないようにし、Ubuntuの現在の操作と30日保持を維持しつつmacOSの標準IMEと長期メモに対応するため。
- 検証: Emacs 30.2の隔離設定（elpa/elispをコピーしない）で全initをロード。ERT 5件で既定キー、個人上書き、メモ保持、macOS例の削除対象外、不正履歴を確認。共有・例・テストElispのcheck-parensとgit diff --checkも成功。
- 未完了の事項: macOS GUI実機確認、仲間の修正diffとの照合、Git管理外elispの配布・ライセンス整理。コミット・push未実施。外部パッケージ導入済みの実環境確認は利用者と段階的に進める。
- 次にやるとよいこと: Ubuntu再起動後の通常操作確認。仲間はmacOS個人設定例を取り込んで実機確認し、機能差と必要な追加コードの配布方針を検討する。

## 2026-10-05 unameのないSSHホストへのTRAMP接続

- 何をしたか: `inits/tramp.init.el` に、対象ホストのssh/scp方式のOS確認コマンドだけを変更する `:filter-args` adviceを追加した。unameが利用可能なら通常のOS情報を返し、見つからない場合だけ `Linux (uname unavailable)` を返す。`tests/tramp-uname-test.el` に回帰テストを追加した。
- なぜそうしたか: 接続先の通常SSH環境でもunameが利用できず、TRAMP 2.7.3のOS確認がLisp式の読み取りエラーになるため。Linuxであることは過去の接続記録から確認し、他ホスト・他コマンドのエラーを隠さないよう対象を限定した。
- 検証: ERT 3件成功（ssh/scpへの適用、対象外ホスト・別コマンドの維持、unameあり/なしのシェル応答）。実TRAMP接続でもssh/scp両方式でホームディレクトリの存在確認と一覧取得に成功。接続先ファイルは変更していない。`git diff --check` 成功。
- 未完了の事項: 常用Emacsへの設定再読み込みと利用者による通常操作の確認。ファイル保存・転送は検証していない。
- 次にやるとよいこと: 設定を再読み込みし、対象接続を再作成する。TRAMP更新時はOS確認コマンドが変わっていないか確認する。

## 2026-10-05 uname回避の対象をヘテムルへ拡大

- 何をしたか: uname回避の対象を単一ホストから `.heteml.net` のSSHホスト全体へ拡大した。SSH別名は利用者のSSH設定に対する `ssh -G -F` のHostNameから判定する。
- なぜそうしたか: 利用者の指定により、ヘテムルの他の接続先にも適用するため。IncludeやHostワイルドカードはOpenSSHに解釈させ、ドメイン末尾の一致で対象を限定した。
- 検証: 独立したSSH設定によるERT 4件成功。直接ホスト・別名・大文字・末尾ドット・紛らわしい別ドメインの除外・unameあり/なしを検証。既存接続先でssh/scp両方式の実接続と一覧取得に成功。git diff --check成功。
- 未完了の事項: 常用Emacsへの設定再読み込み。別のヘテムル契約環境での実接続は未検証。
- 次にやるとよいこと: 設定を再読み込みし、通常運用で確認する。

## 2026-10-17: mainでPGTKのキー交換を有効化

- 何をしたか: 依頼に従いmain上で、Ctrl/Super交換の適用条件をX11だけでなくPGTKにも拡張。設定項目の説明も更新。稼働中PGTK Emacsにも既存の my-set-ctrl-key を実行して反映し、x-ctrl-keysym=super、x-super-keysym=ctrl を確認。
- なぜそうしたか: Wayland版を通常利用する際も、従来の物理キー操作を維持するため。タブ実験は有効にしていない。
- 検証: PGTK版30.2のバッチで既存設定テスト5件が成功。git diff --checkも成功。実際の物理キー入力は未確認。
- 未完了の事項: なし（入力の使用感は利用者による確認が必要）。
- 次にやるとよいこと: 普段のショートカットで交換の挙動を確認し、必要に応じてWayland固有の設定を調整する。

## 2026-10-17: PGTKの修飾キー名を修正

- 何をしたか: mainのmy-set-ctrl-keyで、PGTKのx-super-keysymにcontrolを設定し、X11では従来のctrlを維持。起動時に適用され、再起動で有効になる。
- なぜそうしたか: xremapの全体交換をEmacs側で戻す際、PGTKはmodifier-valueプロパティを参照する。実機でctrlのプロパティはnil、controlは67108864と確認した。従来指定ctrlがPGTKでは無効で、交換の片側だけが適用されていた。物理Ctrl+Xがs-xとしてkill-regionになる原因をこれまでの説明では捉えられていなかった。別途xremapのEmacs判定は小文字emacsへ変更済み。
- 検証: PGTK版の既存設定テスト5件とgit diff --checkが成功。稼働中Emacsへcontrol/superを指定し、双方のmodifier-valueが有効なことを確認。利用者は一時反映より再起動での検証を希望。
- 未完了の事項: 再起動後の物理Ctrl+X→Ctrl+F、Ctrl+A、Super+Aの操作確認。
- 次にやるとよいこと: Emacsを通常どおり再起動し、ファイルを開く・行頭移動・全選択が期待どおりか確認する。

## 2026-10-17: mainへ切り替え可能なタブを取り込み

- 何をしたか: 利用者の依頼で、experiment/editor-tabsのモジュール・テスト・テーマ差分を現在のmainへ取り込み。通常起動でmy/editor-tabs-modeを有効化し、同名コマンドで解除・再有効化できる。PGTKのcontrol/super指定は現行mainを維持し、旧ブランチの移行途中の設定や過去ログは取り込んでいない。
- なぜそうしたか: ブランチを切り替えずに、安定したWayland設定でタブを積極的に試せるようにするため。対象はFOEBと共有、Diredは対象外、順序固定・新規末尾追加、左右ペインとフレームで一覧を共有。外部ライブラリの追加・変更はなし。
- キー: C-M-←/→で前後移動、C-tで空のtext-modeタブを追加。旧ブランチでキー交換の調査中に追加したM-s-矢印とs-tの代替割り当ては取り込まず、Anythingなどの既存Super系ショートカットを維持。モード解除時はキーを含む設定を復元し、開いているバッファは残す。
- 検証: タブERT6件、既存設定5件、TRAMP4件の計15件が成功。タブテストはload-prefer-newerを有効にし、既存FOEBの古いelcではなく新しいソースで再確認。git diff --checkが成功。独立したD-Busとheadless Westonで、設定コピーとFOEBを読み込むPGTK Emacs 30.2を起動し、起動時のモード有効化、修飾キー値、C-t/C-M-矢印、編集・Diredペインのタブ領域を確認。PNG書き出しを目視してタブ描画も確認（任意パッケージは省略した隔離環境）。
- 未完了の事項: 普段のデスクトップでの物理キー・マウス操作と、多数タブ・分割時の使い心地の確認。
- 次にやるとよいこと: Emacsを再起動して試す。必要時はM-x my/editor-tabs-modeで解除。利用者の希望に合わせ、普段のEmacsへ一時反映する操作は行っていない。

## 2026-10-17: Anything の旧 cl 依存を cl-lib へ移行

- 何をしたか: 使用中の Anything 本体・config・match-plugin・gtags の4ファイルを `vendor/anything/` に複製して移植した。ELPA 配下は変更せず、`inits/anything.init.el` で修正版を優先する。原本のハッシュ、差分、GPLのライセンス本文、保守・検証方法を同梱した。独自の focus-on-editable-buffers に旧 cl の使用はなく変更不要だった。
- なぜそうしたか: 操作感を維持して非推奨依存を除去し、ELPA の再インストール後も修正を保持するため。旧 cl の dolist/dotimes advice、動的 flet、special 宣言、lexical-let の遅延キャプチャも明示的に移行した。子 Emacs 用のプログラム文字列も対象にした。lexical-binding は nil を維持し、新規外部依存は追加していない。
- 検証: 原本で Package cl is deprecated と anything-gtags の loop 警告を再現。旧 cl/cl-compat の require を禁止したソース環境で11件、コンパイル済み環境で同じ11件成功。元のELPA版でも11件成功して振る舞いを比較。子Emacsでコピー・上書きを実行。package-initialize後の読み込み・キー・候補構成・独自候補の3件も成功。4ファイルのバイトコンパイル成功、旧 cl は未ロードで旧 cl の非推奨警告なし。通常設定全体も設定ディレクトリとサーバー起動を分離したバッチで読み込み、修正版の選択と候補構成を確認した。既存の共有設定5件・タブ6件も成功。
- 残る事項: foreign-regexp と ace-jump-mode がそれぞれ旧 cl を要求するため、通常起動では Package cl is deprecated が残る。読み込み元をトレースで特定し、修正範囲外として両者は変更していない。Anything 自体にも旧 cl と無関係な既存のコンパイル警告は残る。
- 次にやるとよいこと: 通常Emacsを再起動して、C-; の候補・絞り込み、Tab のアクション、C-d/s-w の削除、日本語入力、M-.、C-^ を確認する。GUIの描画・フォーカス・物理キー入力、SSH/FTPの実接続は未検証。手動確認項目は `vendor/anything/README.md` に記載。

## 2026-10-17: foreign-regexp の旧 cl 依存を解消

- 何をしたか: 元の ELPA パッケージは変更せず、`vendor/foreign-regexp/` に cl-lib 移植版と小さなクロージャ用補助ファイルを配置した。`inits/search-center.el` で修正版を優先する。原本SHA-256、差分、GPL-3.0-or-laterのライセンス本文、検証・保守方法を同梱した。旧clを除外するための一時スタブをAnything起動テストから外し、実際のforeign-regexpと組み合わせて検証するようにした。Anythingの説明も現在の依存状況へ更新した。
- なぜそうしたか: 既存のPerl検索・置換・プリセットとキーを維持し、再インストールで修正を失わずにPackage cl is deprecatedを解消するため。名前の変更だけでなく、lexical-letの捕捉を限定的な補助関数・タイマー引数へ移し、検索関数の一時差し替えと置換ループのfletをcl-letfへ移行した。本体は動的束縛を維持した。ソース読込時に表面化する2つの常時有効な非増分検索adviceはadvice-addへ移行し、regexp-typeの初期値を生成コードのコンパイル前に宣言した。警告抑制設定は追加せず、原本末尾のコンパイル警告抑制指定も引き継がなかった。新しい外部依存は追加していない。
- 検証: 旧cl/cl-compatのrequireを禁止したソース環境で16件成功。コンパイル済みの2ファイルでも同じ16件成功、コンパイル中も旧clは未ロード。元ELPA版で共通の11件成功（移植固有5件は明示的にスキップ）。実際のPerlで前後検索、キャプチャ、日本語、範囲・件数・オプション、確認付き置換、ゼロ幅置換、quote-meta、search-centerの領域置換を検証。フックの自己解除・再帰防止、遅延用の文字列保持、RE-Builder/isearchの受け渡し、関数の復元、繰り返し検索も確認した。既存Anything11件、起動設定3件、共有設定5件、タブ6件も成功。差分から修正版を正確に復元できることとgit diff --checkを確認。
- 起動確認: 通常設定全体を、設定ディレクトリ・履歴保存先・サーバー起動を分離したバッチで読込。Anythingとforeign-regexpの修正版が選ばれ、旧clは未ロードで、起動時の警告は出なかった。常用セッションは変更していない。
- 未完了の事項: 自動検証・実装の残作業なし。GUIでの検索窓・日本語入力・isearch/RE-Builder間の操作は未確認。Perl以外のバックエンドは検証していない。残した旧adviceなどの既存コンパイル警告はあるが、起動時の警告は解消している。
- 次にやるとよいこと: 次の利用時にEmacsを再起動し、普段の検索・置換・プリセット・日本語入力を確認する。原本を更新する場合は同梱ハッシュと差分を確認する。

## 2026-10-19: DebianのMozc起動スクリプトのflavorエラーを修正

- 何をしたか: `early-init.el` を追加し、Debianの起動スクリプトにあるMozc設定が存在するGNU/Linux環境だけで `debian-startup` をaround adviceで包む。cl-progvで引数のEmacs flavorを、その呼び出しの間だけ動的に束縛する。システムファイルや権限は変更せず、全体のsite-start処理も無効化しない。READMEに読み込み時期と適用条件を追記した。
- なぜそうしたか: Debianのdebian-startup.elがlexical-binding: tでflavor引数を束縛する一方、50emacs-mozc.elは動的変数flavorを参照するため。通常のinit.elより前に発生するエラーであり、既にコンパイルされたDebian関数にも対応できる局所的な束縛が必要だった。旧clは使用せず、Emacs標準のcl-libを使う。flavorにグローバル値やspecial宣言を残さない。
- 検証: 実際のDebian起動スクリプトで修正前のvoid-variable flavorを再現。修正後は00debian・dictionaries-common・Mozc・globalをすべてエラーなく読み込み、mozc.elcの検出とflavorの未束縛状態への復元を確認。ERT3件でコンパイル済みの字句束縛関数への適用、別flavorの維持、正常時・エラー時の外側の束縛の復元、実システム起動スクリプトを確認。early-init.elをコンパイルした場合も同じ3件が成功し、コンパイル警告なし。共有設定5件・foreign-regexp16件も成功。site-start相当と通常設定を連続して隔離バッチで読み込み、起動エラー・旧clの読み込みがないことを確認。git diff --check成功。
- 調査事項: foreign-regexpのPerl設定通知3回は、検索窓のcustom-set-variables、テーマ適用時のCustom設定の再計算、ライブラリの起動後アイドルタイマーに由来する。前2経路を呼び出しスタック、最後をタイマー定義で確認した。検索を3重に実行しているわけではない。今回は理由の説明のみの依頼として、この通知やforeign-regexpの設定処理は変更していない。
- 未完了の事項: 実装・自動検証の残作業なし。普段のGUIでの再起動とMozc入力は未確認。
- 次にやるとよいこと: Emacsを通常どおり再起動して50emacs-mozcのエラーが消えることと日本語入力を確認する。Debian側の修正時にはこの回避策が引き続き必要か見直す。

## 2026-10-19: タブ操作にSuper系の実入力を追加

- 何をしたか: 利用者の適用依頼に従い、my/editor-tabs-mode-mapにs-tの新規タブ、M-s-←/→の前後移動を追加。既存のC-t、C-M-←/→も維持。起動中Emacsの設定は一時変更せず、再起動で有効になる。
- なぜそうしたか: 稼働中Emacsでタブモードと従来のキー割り当ては有効だったが、直近入力はs-t、M-s-矢印であり、新規タブが未割り当て・移動がAnything起動となっていた。実験をmainに取り込む際に外した代替割り当てを、モード内だけに戻す。OSやxremapの修飾キー設定は変更しない。
- 検証: 両系統の割り当て・モード解除時の復元・C-tとs-t双方からの新規作成を含むタブERT6件、既存設定ERT5件の計11件が成功。git diff --checkも成功。
- 未完了の事項: 再起動後の普段の物理キー入力での確認。変更は未コミット。
- 次にやるとよいこと: Emacsを再起動して新規タブと前後移動を確認。my/editor-tabs-modeをオフにすればM-s-矢印のAnythingなど元の割り当てへ戻る。

### 動作確認とコミット

- 利用者がキー操作の成功を確認したため、上記の実操作確認待ちは解消。依頼に従い設定・テスト・記録をコミットし、既存のmainの未送信コミットと合わせてorigin/mainへpushする。残作業なし。

## 2026-10-20: PGTKの日本語入力をEmacs専用Mozcへ統一

- 何をしたか: 利用者がEmacs専用Mozcへの統一を選択したため、`inits/mozc.init.el` にPGTKのGTK入力コンテキストを無効にする処理を追加。Mozcが読み込めた場合だけ適用し、将来のPGTKフレームもafter-make-frame-functionsで処理する。既存の変換キーで有効化・無変換キーで確定後に無効化する設定を維持。READMEと回帰テストを追加した。常用セッションへの途中適用は行わず、再起動で反映する。
- なぜそうしたか: 実行中Emacsを読み取り確認したところ、デスクトップ側のPGTK入力オーバーレイがあり、Emacsのmozc-mode有効バッファはゼロ、helper未起動、Mozc用minor-mapも未登録だった。xremapのCtrl/Super交換をEmacs内で戻す前にGTK側のMozcがキーを受け取るため、Ctrl+k/jが変換に使われず、Emacsの削除・改行へ流れる状況と一致する。Emacs用Mozcなら修飾キーの再変換後に処理できる。OS側のxremap・Mozc設定やキーバインドは変更していない。
- 検証: ERT4件でPGTKのみの適用、他バックエンドの維持、MozcなしではGTK入力を変更しないこと、後から作るフレームのフック、C-k/C-jのMozcへのキー変換を確認。共有設定5件・Anything起動3件も成功。バイトコンパイルにエラーなし、git diff --check成功。
- 分離GUI検証: 独立したD-Bus、headless Weston、別のXDG設定・キャッシュ・runtimeディレクトリでPGTK Emacsを起動。Mozc設定だけを一時領域へ複製し、別のIPCファイルとMozcサーバーを使用した。実際のMozcで架空のkana入力からC-k→カタカナ、C-j→ひらがな、Enter→かなの確定を確認した。通常セッションへのキー送信・設定変更やユーザー辞書の複製はしていない。検証用WestonとMozcサーバーは終了した。
- 補足: 現在のMozcキー設定ではC-jはDisplayAsHiraganaで、Commitではない。利用者へ説明し、この割り当ては変更していない。
- 未完了の事項: 再起動後の実キーボードによる入力は未確認。分離GUI検証は合成したEmacsイベントと実Mozcの経路を確認したもので、GNOMEやxremapからの物理キー入力を自動確認したものではない。
- 次にやるとよいこと: Emacsを再起動し、変換キーで日本語入力を有効にした後、Ctrl+k、Ctrl+j、Enterを確認する。

- 追記: 利用者が再起動後の実操作で修正を確認済み。

## 2026-10-20: GTK側のMozcへ戻し、二重の修飾キー交換を解消

- 何をしたか: 利用者の希望でGTK入力を選択できる `my/pgtk-use-native-ime` を追加した。共有の既定は従来のEmacs専用Mozcを維持し、この環境のGit管理外の `local/settings.el` ではGTK入力を選び、Emacs内のCtrl/Super交換を無効化した。READMEと入力経路の回帰テストも更新した。
- なぜそうしたか: GTKはEmacsの修飾キー再解釈より先に入力を処理するため、OS側で交換しEmacsで戻す構成ではGTK側MozcへSuper+k/jが届く。Emacsに限り両方の交換を外し、GTKとEmacsが同じCtrl/Superを受け取る構成にした。当初の交換理由は設定だけでは断定しない。
- 外部設定の反映: 対象ファイルとサービスへの影響を説明し、利用者から明示的な反映承認を受けた後、xremapの設定2ファイルを日時付きディレクトリへバックアップして変更した。Emacs以外への交換は維持し、Emacsのウィンドウ配置ショートカットも同じ物理Super+Shift+wで動くよう調整した。xremapを再起動しactive/running、ExecMainStatus=0、NRestarts=0を確認。切り替え直後のキー不整合を避けるため、常用Emacsの修飾キー設定だけを同期し、GTK入力経路の切り替え自体はEmacs再起動に委ねた。編集バッファや未確定文字列は操作していない。
- 検証: 入力経路ERT5件、共有設定ERT5件、Anything起動ERT3件が成功。xremap構文検証と変更前後のYAML構造比較で他アプリの設定維持、Emacsの修飾キー交換除外、ウィンドウ配置操作の維持を確認。独立したD-Bus・headless Weston・一時XDG領域のPGTKで、GTK入力有効、Emacsの修飾キー未交換、mozc-mode非稼働を確認。git diff --check成功。外部ライブラリの追加・更新はしていない。
- 検証上の制限: 独立したIBusコンテキストによる変換テストも試みたが、エンジンがdummyのままでMozcへ切り替わらず、Ctrl+k/jの変換動作は検証できなかった。この結果を実際のGTK変換の失敗または成功とは扱わない。普段のGNOMEセッションへの合成キー送信は行っていない。
- 未完了の事項: Emacs再起動後の実キーボード入力。GTK候補表示、未確定文字列でのCtrl+k/Ctrl+j、通常のCtrl+x Ctrl+f・Super系操作、Super+Shift+wによる配置を利用者に確認してもらう。現在のMozcキー設定はCtrl+jがひらがな表示、Enterが確定であり変更していない。変更は未コミット。
- 次にやるとよいこと: 利用者の実操作確認後、必要があれば追加調整し、依頼に応じて共有変更をコミットする。個人設定と外部xremap設定はこのリポジトリのGit管理外。

### 実操作確認とコミット

- 利用者がEmacs、xremap、他アプリの操作感に問題がないことを確認し、両リポジトリのコミットを依頼した。上記の利用者による実操作確認待ちは解消。共有設定・テスト・README・記録をコミットする。Git管理外の個人設定は従来の運用どおり管理対象に追加しない。追加の修正事項なし。


## 2026-10-20 GTK入力への変更を取り消し

- 何をしたか: 利用者の「もどしてください」に従い、直前のGTK入力対応に含まれる設定変更を復元した。既存の記録とコミット履歴は保持する。Emacs専用Mozcと従来のCtrl/Super二重交換へ戻し、今回だけのEmacs個人設定は一時領域へ保存したうえで通常の読み込み対象から外した。xremapを再起動し、常用Emacsの修飾キーも同期した。
- なぜそうしたか: デスクトップのクリップボード履歴はSuper+F1で起動し、物理Ctrl+F1からそのイベントを送る必要がある。EmacsだけOS側の交換を外すと、Emacsにフォーカスがある場合だけこの共通ショートカットが変わることを利用者が確認した。GTKより前の修飾キー処理にはデスクトップ共通ショートカットへの影響もあり、当初のキー交換構成にはそれを維持する意味があった。
- 検証: 復元したxremap設定のvalidate-config成功、サービスactive/running、ExecMainStatus=0、NRestarts=0を確認。Emacs側の復元後の入力経路ERT4件と共有設定ERT5件が成功。
- 未完了の事項: 現在のEmacsのGTK入力コンテキストは未確定入力へ干渉しないよう途中変更せず、専用Mozcへの復元はEmacs再起動で反映する。実キーによるクリップボード履歴と変換操作の再確認は利用者に依頼する。
- 次にやるとよいこと: Emacsを再起動し、物理Ctrl+F1による履歴呼び出し、およびEmacs専用MozcでCtrl+k/jが使えることを確認する。取り消しは両リポジトリの追加コミットで記録し、過去の履歴は書き換えない。

## 2026-10-20: Super+F1を保ったGTK入力の再調査（未反映）

- 維持する条件: デスクトップ共通のSuper+F1は物理Ctrl+F1で呼び出す。xremapの全体交換とEmacs内で戻す処理にはこの共通操作を保つ意味があり、Emacsだけ全体交換から除外する案は再採用しない。利用者は取り消し後に操作が戻ったことを確認した。
- 調査したこと: 常用設定を変更せず、一時領域でEmacsのj/kだけをxremapでCtrl/Super相互変換し、GTKで未消費の入力をEmacsのkey-translation-mapで元の意味へ戻す案を検証した。正確一致を使えばF1やMeta付き操作は対象から外せる。Mozcの独立IBus環境ではglobal engineの選択も行うことで実エンジンを有効にでき、kana入力、Ctrl+kでカタカナ、Ctrl+jでひらがな、Enterでかな確定を確認した。以前のdummy engineの制約は、このエンジン単体の検証については解消した。
- 分かった制約: 単純な相互変換は既存キーボードマクロを再変換する。マクロ実行時だけ変換をスキップする案ではバッチの通常キー・削除・改行・既存マクロ等6件は通ったが、分離GUIの実コマンドループでは新規マクロに変換前のs-kが記録されることが判明した。既存マクロと新規マクロを同時に保つ解決とはいえず、採用しない。分離GUIの一部試行ではheadless Westonの入力seatがないことに起因するGDKエラー・タイムアウトもあり、全経路の検証成功とは扱わない。
- 何を維持したか: Emacs・xremapの常用設定とサービスには変更を加えていない。GTK化は未反映。先の取り消しコミットを維持する。試験データ・設定は一時領域のみで、試験が作成した空の自動保存一覧は削除した。
- 未完了の事項: 物理Ctrl+F1、通常編集、既存・新規マクロを維持するGTK入力経路の設計。設定だけで副作用なく完全解消できるかは未確定。
- 次にやるとよいこと: 再開時はGTKへ渡す修飾キーだけを補正できるかをEmacs PGTK実装側から調査し、入力記録やGNOME共通ショートカットへの影響も含めて検証する。既存の全体交換を外す方法や、問題を隠すためだけのキーバインド変更は避ける。

## 2026-10-21: Mozcの候補表示をエコーエリアへ変更

- 何をしたか: スクリーンショットで候補の重ね描きと本文が混在する表示を確認し、利用者の依頼で `inits/mozc.init.el` のMozc読み込み後に `mozc-candidate-style` を `echo-area` に設定した。常用Emacsも候補オーバーレイが存在しないことを確認したうえで、この変数だけ反映した。
- なぜそうしたか: 本文上に候補を重ねるoverlay方式を避け、画面下部のエコーエリアで表示するため。描画が崩れる詳細原因の特定・overlay実装自体の修正ではない。専用Mozc、Ctrl/Super交換、キー設定、xremapは変更しない。
- 検証: バッチ読み込みでecho-areaの設定値と描画先のディスパッチを確認し、既存の入力経路ERT4件が成功。常用セッションの設定反映もecho-areaの応答を確認。git diff --check成功。外部依存の追加なし。
- 未完了の事項: 実画面での候補表示と使い心地は利用者の確認待ち。エコーエリアは他のメッセージと共用し、入力位置から離れる。変更は未コミット。
- 次にやるとよいこと: 普段の日本語入力で予測候補と変換候補を表示し、本文との重なりがなくなることを確認する。候補の一覧性が足りなければ別途検討する。

### 表示確認とコミット

- 利用者が候補表示の改善を確認し、コミットを依頼した。今回の実画面確認待ちは解消。候補表示設定と、直前のGTK再調査を含む未コミットの作業記録を保存する。追加の修正事項なし。GTK入力への再移行は当面見送り、Emacs専用Mozcを継続する。

## 2026-10-21: 物理Ctrl+tのsmartrep割り当てを復元

- 何をしたか: タブ用minor-mapのC-tから新規タブを外し、s-tだけを残した。起動中Emacsにもこのキー削除だけを反映した。テストはs-tでの新規作成に改め、タブ有効時もグローバルC-tのprefixとC-t n/C-t C-tが維持される回帰確認を追加した。
- なぜそうしたか: タブ機能がC-tとs-tを同時に占有し、既存のsmartrep用C-t prefixを隠していた。現在のxremapとEmacsの二重交換では物理Ctrl+tがC-t、物理Super+tがs-tになるため、前者はsmartrep、後者は新規タブとする。Mozcとxremapは変更していない。
- 検証: タブERT7件成功、git diff --check成功。常用EmacsでもC-tがprefix、C-t nとC-t C-tがmc/mark-next-like-this、s-tがmy/editor-tabs-newであることを確認した。
- 未完了の事項: 利用者による実キー操作確認。変更は未コミット。
- 次にやるとよいこと: 再起動せず、物理Ctrl+tからsmartrepを利用し、物理Super+tで新規タブが開くことを確認する。

### 実操作確認とコミット

- 利用者が修正を実操作で確認し、コミットを依頼した。上記の確認待ちは解消。キー割り当て修正、回帰テスト、作業記録をコミットする。追加の修正事項なし。

## 2026-12-02: Mozcとmultiple-cursorsの連携を修正

- 何をしたか: `inits/mozc-multiple-cursors.el` を追加し、Mozcの変換イベントは一度だけ処理し、確定文字列だけを各カーソルに配布するようにした。`mozc.init.el` の既存選択範囲削除は複数カーソル時のみ抑制し、`keyboard.init.el` の独自Undoは一度だけ実行するよう指定した。自動生成の.mc-lists.elと外部パッケージ本体は変更しない。
- 理由: 変換セッションの多重操作による本文の破損、Undo不能を防ぐ。未確定時の選択範囲は維持し、確定時に一括置換する。途中でエラーが起きた場合は変更を巻き戻す。
- 検証: Mozc応答を模擬した連携ERT14件と既存入力経路ERT4件が成功（合計18件）。4行置換、キャンセル、連続確定、漢字、無変換、通常入力、Undo/Redo、独自Undo、英数字fallback、途中失敗時の巻き戻しを確認。依存追加なし。
- 未完了: 実Mozcサーバーとの変換・候補表示、通常のWayland画面上の操作感は未確認。
- 次にやるとよいこと: Emacs再起動後、捨てバッファで複数選択から日本語入力、確定、キャンセル、Undo/Redoを試す。

## 2026-12-02: 仮想カーソルによる後続文字の表示ずれを軽減

- 何をしたか: `inits/multiple-cursors-display.el` を追加し、グラフィカルな縦棒型の仮想カーソルを、文字幅が等しいときは左端の縦棒と次の文字の合成グリフで描画する。行末、タブ、特殊表示、幅が合わない場合は1ピクセル幅の縦棒にする。テキスト変更時は古い合成表示を破棄する。矩形型・端末表示・外部パッケージ本体は変更しない。
- 理由: multiple-cursors標準のbefore-stringによる縦棒が1文字分の表示幅を取り、本文の列がずれるため。本文やカーソルの操作には介入しない。
- 検証: 新規表示ERT7件、Mozc関連ERT18件、タブERT7件が成功。独立D-Bus・headless Weston・一時XDG領域のPGTKで実multiple-cursorsによる4行の表示をPNGで確認し、各行の後続文字X座標が42pxで一致した。日本語文字・空白・タブ・行末の試作表示も確認。外部依存追加なし。
- 未完了: 通常デスクトップ・普段のフォントでの表示は利用者の確認待ち。合成時は縦棒が文字色になり、非合成時は最大1pxの幅を使う。
- 次にやるとよいこと: Emacs再起動後に複数カーソルを表示し、文字位置と視認性を確認する。必要なら `my/mc-compact-bar-cursors` をnilにして旧表示に戻せる。直前のMozc修正は利用者の実操作で成功確認済み。

## 2026-12-02: multiple-cursorsの終了処理と再選択を修正

- 何をしたか: `inits/multiple-cursors-session.el` を追加し、C-gは全カーソルの選択状態から一度だけ終了判定する。選択が残る場合は各選択を解除し、なければモードを終了する。異常終了後と主要選択コマンドの開始前、初期選択中断時にmultiple-cursorsの残留オーバーレイを除去する。
- 理由: 本体標準のC-gは各仮想カーソルでも実行され、選択状態が混在すると処理途中で全カーソルが削除される。Marker does not point anywhereエラーと残留カーソル、再選択時の重複を本体単体でも再現した。
- 検証: 新規セッションERT7件と既存表示・Mozc・タブ関連ERT32件の合計39件が成功。分離PGTK/Wayland環境で4行への日本語挿入、混在する選択状態のC-g解除と再選択、終了後の残留オーバーレイ0件を確認。smartrepを経由したキー入力の連続操作はバッチERTでも確認。外部依存追加なし。
- 未完了: 普段のEmacsで最初に選択状態が不一致になる詳細経路は未特定。実操作は利用者の確認待ち。
- 次にやるとよいこと: 再起動後に同じ4行で複数選択・日本語入力・C-g・再選択を繰り返す。選択が残る場合はC-gを2回押す。表示改善は利用者の実画面で確認済み。

## 2026-12-02 Markdownのコード表示

- フェンスとコードスパンを識別して専用faceを適用。編集時の再判定と見出しキーを含むERT 4件が成功。次は実文書で配色を確認。引用・リスト内の入れ子は未対応。

## 2026-12-02 プレインテキストでMarkdown編集を既定にする

- 新規タブ、名前付きメモ、通常のテキストファイルでMarkdownの色と見出しキーを有効化。専用モードの選択を尊重し、generic-x が見出しをコメント扱いする場合を補正した。
- モード設定とPHPパッケージを読み込んだバッチERT 6件成功。次は実際のメモで適用範囲を調整する。

## 2026-12-02 scratchを走り書き用にする

- 普段の使い方に合わせ、初期モードをtext-modeにし、scratchでもメモ用のmd-modeを有効にした。見出しキー、コード色、ファイルに結び付かないことを含むバッチERT 7件成功。次は実際の走り書きで操作感を確認する。

## 2026-12-02 メモとメールで引用色を共通化

- text-mode・mail-mode・自作md-modeで、行頭の連続する > の数に応じた3段階の引用色を共有。空白を任意にし、Markdownのコード色を優先した。
- 各モードの引用深度とコードの優先順位を含むERT 8件成功。次は普段のメール下書きで視認性を確認する。

## 2026-12-23 Markdownの強調と見出し2を明るくする

- 強調にMarkdown専用faceを設けて赤紫を明るくし、見出し2の赤橙も調整。バッチERT 8件成功。次は実画面で明るさを確認する。
