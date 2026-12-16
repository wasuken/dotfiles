#!/bin/sh
set -eu

# 空なら上流の HEAD。固定する場合はコミット ID またはタグを指定する。
CENTAUR_REF=""

if ! command -v git >/dev/null 2>&1; then
  printf '%s\n' 'git が PATH に無いので中断します(インストールはしません)' >&2
  exit 1
fi

clone_centaur() {
  centaur_dir="$HOME/.emacs.d"

  if [ -e "$centaur_dir/.git" ] || [ -L "$centaur_dir/.git" ]; then
    printf '%s\n' 'Centaur は clone 済みなのでスキップ'
    return 0
  fi

  if [ -e "$centaur_dir" ] || [ -L "$centaur_dir" ]; then
    if [ ! -d "$centaur_dir" ]; then
      printf '%s\n' '~/.emacs.d がディレクトリではないので clone しません' >&2
      return 0
    fi
    # 隠しファイルとリンクも含め、既存の内容を保護する。
    for entry in "$centaur_dir"/* "$centaur_dir"/.[!.]* "$centaur_dir"/..?*; do
      if [ -e "$entry" ] || [ -L "$entry" ]; then
        printf '%s\n' '~/.emacs.d が空ではないので clone しません' >&2
        return 0
      fi
    done
  fi

  printf '%s\n' 'Centaur を ~/.emacs.d に clone します'
  git clone --depth 1 https://github.com/seagle0128/.emacs.d.git "$centaur_dir"
  if [ -n "$CENTAUR_REF" ]; then
    (
      cd "$centaur_dir"
      git fetch --depth 1 origin "$CENTAUR_REF"
      git checkout FETCH_HEAD
    )
  fi
}

warn_missing() {
  if ! command -v "$1" >/dev/null 2>&1; then
    printf '%s が PATH に無いので、%sはできません(インストールはしません)\n' "$1" "$2" >&2
  fi
}

clone_centaur

# 根拠: Centaur README と https://www.lazyvim.org/ の Requirements。
# PATH の存在確認のみ。バージョン確認やインストールは行わない。
warn_missing emacs 'Emacs の起動'
warn_missing nvim 'Neovim の起動'
warn_missing rg 'ripgrep による全文検索'
warn_missing fd 'fd によるファイル検索'
warn_missing curl 'blink.cmp 用のダウンロード'
warn_missing tree-sitter 'nvim-treesitter 用のパーサー生成'
if ! command -v cc >/dev/null 2>&1 && ! command -v gcc >/dev/null 2>&1; then
  printf '%s\n' 'cc または gcc が PATH に無いので、nvim-treesitter 用のパーサーのコンパイルはできません(インストールはしません)' >&2
fi

exit 0
