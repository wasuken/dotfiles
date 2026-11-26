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
