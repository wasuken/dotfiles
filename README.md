# dotfiles

Linux / macOS 向けの個人設定。既存のリポジトリを chezmoi のソースとして使い、Centaur Emacs の個人設定と LazyVim を管理する。

## 構成と管理対象

`.chezmoiroot` に `home` を指定し、chezmoi の管理領域を `home/` 以下に限定している。

```text
dotfiles/
├── .chezmoiroot                 # 内容は home
├── home/
│   ├── .chezmoiignore           # キャッシュ・ローカル設定等の除外
│   ├── dot_emacs.d/
│   │   └── custom-post.el
│   └── dot_config/nvim/         # LazyVim 設定と lazy-lock.json
├── setup.sh                    # Zsh・Sway のセットアップ
├── setup/                      # 既存のセットアップスクリプト
├── emacs/                      # 旧 Emacs 設定
├── sway/
└── zsh/
```

| 対象 | 方針 |
| --- | --- |
| `~/.emacs.d/custom-post.el` | chezmoi で管理 |
| `~/.config/nvim/` | chezmoi で管理。`lazy-lock.json` も含む |
| Centaur 本体（`init.el`、`lisp/` など） | 上流 `seagle0128/.emacs.d` の clone を別途使用 |
| `custom-pre.el`、`custom-example.el` | 現在は管理対象外 |
| `custom.el`、`custom-local.el` | 端末固有の設定として管理対象外 |
| Emacs のキャッシュ・パッケージ、nvim のプラグイン本体 | 管理対象外 |
| リポジトリ直下の旧設定・`setup.sh`・`setup/` 等 | Git には残し、chezmoi では配布しない |

除外パターンの詳細は [home/.chezmoiignore](home/.chezmoiignore) を参照。API キー、トークン、認証ファイルなどの秘密情報は追加しない。除外パターンだけで秘密情報を完全に防げるわけではないため、追加前とコミット前に内容を確認する。

## chezmoi の設定

chezmoi は事前にインストールしておく。このリポジトリのセットアップスクリプトではインストールしない。

現在の配置は `/home/wasu/dotfiles`。`~/.config/chezmoi/chezmoi.toml` に次を設定する。

```toml
sourceDir = "/home/wasu/dotfiles"
```

別の端末や macOS では、実際のリポジトリの絶対パスに置き換える。既存の chezmoi 設定がある場合はバックアップを取り、他の設定を残して `sourceDir` だけを変更する。

```sh
chezmoi source-path
chezmoi managed
chezmoi diff
```

この配置では `chezmoi source-path` が `/home/wasu/dotfiles/home` を返す。`chezmoi managed` で管理対象を、`chezmoi diff` で端末への適用差分を確認できる。

## 別の端末への適用

1. このリポジトリを clone し、上記の `sourceDir` を設定する。
2. Centaur 本体を `~/.emacs.d` に別途用意する。既存のディレクトリがある場合は、そのまま clone コマンドを実行しない。
3. 既存の設定をバックアップし、適用差分を確認する。

```sh
chezmoi managed
chezmoi diff
# 差分を確認した後に適用
chezmoi apply
```

`chezmoi apply` は管理対象のファイルを更新する。Centaur 本体のインストールや更新は行わない。LazyVim のプラグイン本体は Git に含めず、適用後に Neovim を起動して lazy.nvim にインストールさせる。

## 設定の更新

実際に使うファイルを編集し、変更した対象だけを `chezmoi add` で取り込む。

```sh
# Emacs の個人設定を編集した場合
chezmoi add ~/.emacs.d/custom-post.el

# LazyVim の設定を編集した場合
chezmoi add ~/.config/nvim

chezmoi diff
cd /home/wasu/dotfiles
git diff -- home/
git status --short
```

取り込み後、実ファイルとソースが一致していれば `chezmoi diff` は空になる。取り込まれた変更自体は `git diff -- home/` で確認する。

コミット時は対象のパスを明示し、無関係な変更や秘密情報が含まれていないことを確認する。

```sh
git add -- home/dot_emacs.d/custom-post.el
# nvim の変更を含める場合
git add -- home/dot_config/nvim/
git diff --cached --stat
git diff --cached
git commit -m "Update editor settings"
```

## Emacs の端末固有設定

`custom-post.el` の末尾で次を読み込む。

```elisp
(load (locate-user-emacs-file "custom-local.el") t)
```

端末固有の設定は `~/.emacs.d/custom-local.el` に書く。ファイルがなくてもエラーにはならない。`custom.el` は管理せず、既存の設定を自動で移動しない。

Centaur 本体を追加しないよう、`chezmoi add ~/.emacs.d` は使わず、個人設定のファイルを明示する。

## 既存の setup.sh

`setup.sh` は次の2本だけを順に呼び出す。

- `setup/setup-zsh.sh`：`~/.zshrc` のリンクと、存在しない場合の `zsh/config.zsh` 作成
- `setup/setup-sway.sh`：Sway の `config` と `config.d` のリンク

Sway のセットアップは Linux 向け。macOS で `setup.sh` を一括実行しない。Zsh だけを設定する場合は、スクリプトの内容を確認して `sh setup/setup-zsh.sh` を使う。

`setup/setup-emacs.sh` と `setup/setup-lazyvim.sh` は履歴用に残しているが、`setup.sh` からは呼び出さない。今回のエディタ設定には使用しない。旧 `emacs/` や直下の `init.el` を Centaur の設定へリンクしない。

セットアップを実行せずにシェル構文だけを確認する場合：

```sh
sh -n setup.sh
```

## セットアップ

このセクションは Centaur の自動 clone スクリプト追加後の手順。上の「別の端末への適用」にある Centaur の手動準備は、以下の初回セットアップではスクリプトが担当する。対象は Arch Linux と macOS。

### 前提コマンド

スクリプトは `command -v` で PATH 上の有無だけを確認し、バージョンは確認しない。以下の目安は [Centaur README](https://github.com/seagle0128/.emacs.d#readme) と [LazyVim Requirements](https://www.lazyvim.org/#%EF%B8%8F-requirements) に基づく。バージョンの「未確認」は、この2つの資料から最低バージョンを確認できなかったもの。

| コマンド | バージョンの目安 | 用途・根拠 |
| --- | --- | --- |
| `git` | 2.19.0 以上 | Centaur の clone、LazyVim のプラグイン取得。LazyVim 要件 |
| `emacs` | 28.1 以上 | Centaur の起動。Centaur README |
| `nvim` | 0.11.2 以上、LuaJIT ビルド | LazyVim の起動。LazyVim 要件 |
| `rg` | 未確認 | 全文検索。LazyVim の任意ツール ripgrep |
| `fd` | 未確認 | ファイル検索。LazyVim の任意ツール |
| `curl` | 未確認 | blink.cmp 用。LazyVim 要件 |
| `tree-sitter` | 未確認 | nvim-treesitter 用 CLI。LazyVim 要件。利用するプラグイン版の要件も参照 |
| `cc` または `gcc` | 未確認 | nvim-treesitter 用 C コンパイラ。LazyVim 要件 |

セットアップの実行には `chezmoi` も必要（最低バージョンは未確認、スクリプト内のチェック対象外）。上記の任意ツールも、不在時は警告対象に含める。

### Arch Linux

以下は利用者が実行するインストール例。このリポジトリのスクリプトは実行しない。

```sh
sudo pacman -Syu --needed chezmoi git emacs neovim ripgrep fd curl gcc tree-sitter-cli
```

`rg` のパッケージ名は `ripgrep`、`tree-sitter` コマンドのパッケージ名は `tree-sitter-cli`。パッケージ情報は [Arch Linux Packages](https://archlinux.org/packages/) を参照。

### macOS（Homebrew）

Homebrew と Command Line Tools が導入済みであることを前提にする。以下も利用者が実行する例。

```sh
brew install chezmoi git emacs neovim ripgrep fd curl tree-sitter-cli
```

C コンパイラは Command Line Tools の `cc` を使用する。未導入なら `xcode-select --install` で導入し、案内に従う。`curl` など PATH に追加が必要な場合は Homebrew のインストール後の案内に従う。パッケージ情報は [Homebrew Formulae](https://formulae.brew.sh/formula/) を参照。

### 初回セットアップの流れ

1. 上記の前提コマンドを用意し、PATH と必要なバージョンを確認する。
2. `<リポジトリURL>` をこの dotfiles リポジトリの URL に置き換えて実行する。

   ```sh
   chezmoi init --apply <リポジトリURL>
   ```

3. `emacs` と `nvim` をそれぞれ起動する。初回起動時に Centaur と LazyVim がパッケージを自動でインストールするため、ネットワーク接続が必要。

既存リポジトリをすでに `sourceDir` に設定している端末では、新しく init する必要はない。`chezmoi diff` で実行予定を確認し、利用者が `chezmoi apply` する。

`home/.chezmoiscripts/run_once_before_00-clone-centaur.sh` はファイル配置より前に動き、Centaur を `~/.emacs.d` に shallow clone する。その後 chezmoi が `custom-post.el` を同じディレクトリに配置する。

- `git` が PATH に無い場合は終了コード 1 で中断する。chezmoi 自体もリポジトリの取得に git を必要とする。
- `.emacs.d/.git` があれば clone 済みとしてスキップする。上流リポジトリかどうかの検証や更新は行わない。
- `.git` がなく、中身のある `~/.emacs.d` は上書きせず、clone をスキップする。この警告は chezmoi の後続のファイル配置を止めないため、既存設定がある端末では適用差分を確認する。
- clone をスキップした場合も依存チェックは行う。git 以外の依存は警告するだけで、インストールしない。clone・fetch の失敗は中断する。
- `CENTAUR_REF=""` は clone 時点の上流 HEAD を取得する。固定したい場合はスクリプトの変数にコミット ID またはタグを指定する。clone 後に `git fetch --depth 1 origin "$CENTAUR_REF"` と `git checkout FETCH_HEAD` を実行する。既存 clone には適用しない。
- `run_once_` なので同じ内容のスクリプトは成功後に再実行されない。依存の警告や clone スキップも成功扱いになる。スクリプトの内容を変更すると再実行対象になる。
- フォント（`M-x nerd-icons-install-fonts`）と Ghostel のネイティブモジュールは、初回起動時の案内に従う。このスクリプトでは導入しない。
- `setup.sh` は引き続き Zsh と Sway 用。Centaur / LazyVim のセットアップでは実行しない。
