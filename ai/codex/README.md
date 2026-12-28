# Codex 向け個人設定

Claude 向け設定を 2026-09-29 に移植した独立した設定。以後はそれぞれで更新し、必要な変更だけ手動で移植する。`.claude/` の変更は自動反映されない。

## 配置・更新

Python 3.11 以降を用意し、リポジトリのルートで実行する。

```sh
python3 ai/codex/install.py
```

`construct_indivisual_env.sh` からも呼ばれる。Codex 設定だけ更新する場合は上のコマンドでよい。Codex 本体のインストールとログインは端末ごとに行う。

| リポジトリ内の実体 | 配置先 |
| --- | --- |
| `AGENTS.md` | `~/.codex/AGENTS.md` へのリンク |
| `skills/<name>/` | `~/.agents/skills/<name>` へのリンク |
| `hooks.json` | `~/.codex/hooks.json` へのリンク |
| `hooks/*` | `~/.codex/hooks/` の各ファイルへのリンク |
| `config.toml` | `~/.codex/config.toml` へのリンク |

標準の `~/.codex` を対象とする。別の `CODEX_HOME` は、指示・スキル内のパスと不整合になるため拒否する。既存ファイル・異なるリンクと衝突した場合は、上書きせず停止する。内容を確認して統合または退避してから再実行する。`AGENTS.override.md` があると `AGENTS.md` は読み込まれない。

新しいセッションで指示とスキルを確認する。フックは **`/hooks` で定義を確認し、信頼を登録するまで実行されない**。各端末で行い、フック変更時も再確認する。信頼状態・ログイン・履歴・キャッシュは配布しない。

## 設定の管理

共通設定は全てこのディレクトリの実体へリンクする。設定を生成・コピー・マージする処理はない。実体の変更は直接反映されるため、通常の更新で配置コマンドを再実行する必要はない。スキル追加時にはリンクを作るため再実行する。

初回配置時に既存の `~/.codex/config.toml` が通常ファイルなら、内容を変更せず `~/.codex/local.config.toml` へ移動する。認証・履歴・キャッシュはそのまま保持する。既存ファイルと local プロファイルが両方存在する場合は、上書きせず停止する。

端末固有設定は Codex の標準プロファイル機能で読む。次の起動方法を使うと、共通設定の上に local プロファイルを重ねられる。

```sh
codex --profile local
codex exec --profile local '依頼内容'
```

`--profile local` を付けない起動では共通設定だけが適用される。IDE・GUI については使用するクライアントでプロファイルを選べるか確認する。端末固有設定を自動で読み込むシェルラッパーは導入していない。

端末固有のモデル名・接続先・絶対パス・プロジェクトの信頼設定は `local.config.toml` 側で管理する。共通の `xhigh` をサポートしないモデルでは reasoning effort も上書きする。

```toml
# ~/.codex/local.config.toml の例
model_reasoning_effort = "high"

[tui]
alternate_screen = "never"
```

Codex 自身が config.toml に追記すると、リンク先のリポジトリにも変更が残る。端末固有の値が追記された場合は local プロファイルへ移し、共通設定だけをコミットする。

## Claude 版との差異

- PR ガードは `.git` の共通ディレクトリ内の `codex/self-review.json` を使い、Claude 版の記録とは分離する。draft 以外の PR 作成、作成時の reviewer 指定、self-review 記録の欠落・変更・照合不能を拒否する。GitHub 情報の取得には `gh` と認証が必要。
- Codex の `PreToolUse` は `permissionDecision: "ask"` をサポートしない。**reviewer 指定・ready 化のユーザー承認はチャット上の手順**とし、フックによる承認の強制とは区別する。記録が変わっていれば再レビュー後に記録を更新する。`--repo`、REST、GraphQL でのレビュー依頼は照合不能として拒否し、対象リポジトリで `gh pr edit` / `gh pr ready` を使う。
- フックは通常の Bash コマンド文字列を解析する補助ガードであり、任意のスクリプト、動的に組み立てた API 呼び出し、全てのツール経路を強制制御する境界ではない。ガード通過はユーザーの承認を意味しない。
- `.env*` の拒否は `dotfiles-workspace` permission profile でワークスペース内に適用する。従来の `sandbox_mode` / `sandbox_workspace_write` があると profile が無効になるため、配置時に検出して停止する。起動時の `--sandbox` 等でも置き換わる。Linux / WSL では glob 展開深度に上限があるため、深い構成では `glob_scan_max_depth` を調整する。外部 MCP や昇格後のコマンドまで同じ制限が適用されるとはみなさない。
- 案件メモリは Git 共通ディレクトリ内の `codex/memory/` に手動で保存し、`MEMORY.md` を入口にする。これは Codex の自動メモリ機能とは独立した運用。Git 管理外で、端末間では共有しない。Git リポジトリでない作業の保存先は、その案件で決める。
- 組織固有資料は `~/.codex/reference/` に端末ごとに用意する。Claude の資料への自動リンクは作らない。
- BEL 通知と全画面 TUI は移植。Claude 固有のテーマ JSON、未展開の keybindings.json、プラグイン ID、リモート制御・push 通知設定は移植していない。必要なプラグイン・接続は Codex 側で設定する。

## 検証

```sh
python3 -m unittest discover -s ai/codex/tests -v
```

一時ホームへのリンク配置、再実行、既存設定の local プロファイルへの移動、衝突時の停止と、PR ガードの許可・拒否を検証する。ガードの Git 操作は一時リポジトリで実行し、GitHub 応答はテスト内で代替する。実際の PR 操作や投稿は行わない。

参照仕様（2026-09-29）: [AGENTS.md](https://learn.chatgpt.com/docs/agent-configuration/agents-md)、[Skills](https://learn.chatgpt.com/docs/build-skills)、[Hooks](https://learn.chatgpt.com/docs/hooks)、[Permissions](https://learn.chatgpt.com/docs/permissions)、[Config](https://learn.chatgpt.com/docs/config-file/config-basic)。
