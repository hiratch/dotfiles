#!/bin/sh
set -e

# install_user.sh の先頭に入れる逆のチェック
if [ "$(id -u)" -eq 0 ]; then
    echo "エラー: ユーザー環境のセットアップです。sudoを使わずに実行してください。"
    exit 1
fi

echo "=== ユーザー環境のセットアップを開始します (sudo不要) ==="

# 1. Homebrewのインストール (Mac/Linux共通)
if ! command -v brew >/dev/null 2>&1; then
    echo "Homebrewが見つかりません。インストールを開始します..."
    /bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
    
    # インストール直後にbrewコマンドを使えるようにPATHを通す
    OS="$(uname -s)"
    if [ "$OS" = "Linux" ] && [ -x "/home/linuxbrew/.linuxbrew/bin/brew" ]; then
        eval "$(/home/linuxbrew/.linuxbrew/bin/brew shellenv)"
    elif [ "$OS" = "Darwin" ] && [ -x "/opt/homebrew/bin/brew" ]; then
        eval "$(/opt/homebrew/bin/brew shellenv)"
    fi
fi

# 2. Brewfileによるユーザー用ツールのインストール
echo "Homebrewによるパッケージのインストールを実行します..."
if [ -f "$HOME/dotfiles/Brewfile" ]; then
    # fzf, ripgrep, bat などの個人用ツールは Brewfile に記載しておきます
    brew bundle --file="$HOME/dotfiles/Brewfile"
else
    echo "警告: $HOME/dotfiles/Brewfile が見つかりません。スキップします。"
fi

# 3. Byobuなどの設定ファイルのシンボリックリンク展開
echo "設定ファイルのシンボリックリンクを作成しています..."
mkdir -p "$HOME/.byobu"

# Byobuのスクロール設定を強制上書き展開
ln -sf "$HOME/dotfiles/.byobu/.tmux.conf" "$HOME/.byobu/.tmux.conf"

# 他の設定ファイルもここで展開
ln -sfn "$HOME/dotfiles/.zshenv" "$HOME/.zshenv"
ln -sfn "$HOME/dotfiles/.zsh" "$HOME/.zsh"
ln -sfn "$HOME/dotfiles/.bashrc" "$HOME/.bashrc"
ln -sfn "$HOME/dotfiles/.vimrc" "$HOME/.vimrc"
ln -sfn "$HOME/dotfiles/.emacs.d" "$HOME/.emacs.d"
ln -sfn "$HOME/dotfiles/.bc" "$HOME/.bc"
ln -sfn "$HOME/dotfiles/.gitconfig" "$HOME/.gitconfig"
ln -sfn "$HOME/dotfiles/.gitignore" "$HOME/.gitignore"
ln -sfn "$HOME/dotfiles/.screenrc" "$HOME/.screenrc"
ln -sfn "$HOME/dotfiles/Brewfile" "$HOME/Brewfile"

# .claudeディレクトリとkeybindings.jsonのシンボリックリンク展開
mkdir -p "$HOME/.claude"
#ln -sf "$HOME/dotfiles/.claude/keybindings.json" "$HOME/.claude/keybindings.json"
ln -sfn "$HOME/dotfiles/.claude/CLAUDE.md" "$HOME/.claude/CLAUDE.md"
ln -sfn "$HOME/dotfiles/.claude/skills" "$HOME/.claude/skills"
# settings.json の hook は ~/.claude/hooks のスクリプトを呼び、担当（agents）への依頼を検査するので、3 つを揃えて張る
ln -sfn "$HOME/dotfiles/.claude/hooks" "$HOME/.claude/hooks"
ln -sfn "$HOME/dotfiles/.claude/agents" "$HOME/.claude/agents"
ln -sfn "$HOME/dotfiles/.claude/settings.json" "$HOME/.claude/settings.json"
# themes はディレクトリごと張る。/theme の編集機能で色を変えた結果が dotfiles 側に残る。
ln -sfn "$HOME/dotfiles/.claude/themes" "$HOME/.claude/themes"

# Codex は Claude と独立した実体から展開する。単独実行も可能。
python "$HOME/dotfiles/ai/codex/install.py"

echo "ユーザー環境のセットアップが完了しました！"

# マシン固有設定の生成 (Git 管理外のため新しいマシンでは存在しない)
LOCAL_ZSH="$HOME/dotfiles/.zsh/local.zsh"
if [ ! -f "$LOCAL_ZSH" ]; then
    printf "この端末の用途は？ [work/personal]: "
    read -r role
    case "$role" in
        work|personal) ;;
        "") role="work" ;;
        *)  echo "入力を認識できませんでした: $role" ; role="work" ;;
    esac
    cat > "$LOCAL_ZSH" <<EOF
# Git 管理外。マシン固有の設定を置く。
export MACHINE_ROLE=$role
EOF
    echo "MACHINE_ROLE=$role として $LOCAL_ZSH を生成しました。変更する場合は $LOCAL_ZSH を編集してください。"
fi

# git の user 設定の生成 (Git 管理外)。.gitconfig からは [include] で読み込まれる。
# 端末ごとに使い分けるため .gitconfig には持たせない。未設定のまま commit すると git がエラーで止まる。
GITCONFIG_LOCAL="$HOME/.gitconfig_local"
if [ ! -f "$GITCONFIG_LOCAL" ]; then
    printf "git の user.name: "
    read -r git_name
    printf "git の user.email: "
    read -r git_email
    cat > "$GITCONFIG_LOCAL" <<EOF
# Git 管理外。この端末で使う git の身元を置く。
[user]
	name = $git_name
	email = $git_email
EOF
    echo "$GITCONFIG_LOCAL を生成しました。変更する場合は $GITCONFIG_LOCAL を編集してください。"
fi

# macOS: ssh 鍵の Keychain 透過化の案内
# .zsh/.zshrc は macOS では ssh-add を行わず launchd の ssh-agent + Keychain に任せる前提。
# その前提を満たすための初回のみの手動設定 (config 追記 + Keychain 登録) は自動化できないため、
# ~/.ssh/config に UseKeychain が無ければ未設定とみなして手順を表示する。
if [ "$(uname -s)" = "Darwin" ]; then
    if grep -qs 'UseKeychain' "$HOME/.ssh/config"; then
        echo "✓ macOS の ssh Keychain 設定は済んでいます。"
    else
        echo ""
        echo "▲ macOS: ssh 鍵の Keychain 透過化が未設定です。初回のみ以下を実施してください。"
        echo ""
        echo "  1) ~/.ssh/config に追記 (以下をそのままコピペ):"
        echo ""
        echo "Host *"
        echo "  AddKeysToAgent yes"
        echo "  UseKeychain yes"
        echo "  IdentityFile ~/.ssh/id_ed25519"
        echo ""
        echo "  2) パスフレーズを Keychain に登録 (一度だけパスフレーズ入力):"
        echo ""
        echo "ssh-add --apple-use-keychain ~/.ssh/id_ed25519"
        echo ""
        echo "  ※ 鍵ファイル名が異なる場合は ~/.ssh/ を確認して読み替えてください。"
    fi
fi

# macOS: iTerm2 のベル設定の案内
# Claude Code は処理の完了時に BEL を出し、tmux がそれをウィンドウの旗に変えて byobu の
# ステータスバーへ反転表示する。BEL を音にするかは端末側の設定で、iTerm2 のプロファイルは
# plist のネストが深く自動化に向かないため手動で行う。
# 設定済みかの判定は行わない。iTerm2 は設定を終了時にディスクへ書き出すため、
# 直後の plist は実際の状態と一致せず、誤って設定済みと表示する恐れがある。
if [ "$(uname -s)" = "Darwin" ] && { [ -d "/Applications/iTerm.app" ] || [ -d "$HOME/Applications/iTerm.app" ]; }; then
    echo ""
    echo "▲ iTerm2: ベルの設定を手動で行ってください。"
    echo ""
    echo "  Settings → Profiles → Default → Terminal"
    echo ""
    echo "    Silence bell           : ON   ベルで音を鳴らさない"
    echo "    Show bell icon in tabs : ON   音の代わりにタブへ表示する"
    echo ""
    echo "  Claude Code の完了通知は BEL を byobu のウィンドウ反転表示に変える方式のため、"
    echo "  Silence bell が OFF だと処理のたびに音が鳴ります。"
fi
