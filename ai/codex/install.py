#!/usr/bin/env python3
"""Codex の独立設定へシンボリックリンクを作る。Python 3.11 以降。"""

import argparse
import os
from pathlib import Path
import sys

if sys.version_info < (3, 11):
    sys.exit("Codex 設定の配置には Python 3.11 以降が必要です（brew install python）。")

import tomllib


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--home", type=Path, default=Path.home(), help="配置先ホーム（テスト用にも使用）")
    args = parser.parse_args()
    if os.environ.get("CODEX_HOME") and Path(os.environ["CODEX_HOME"]).expanduser().resolve() != (args.home / ".codex").resolve():
        parser.error("この設定は標準の ~/.codex 用です。別の CODEX_HOME には対応していません")
    try:
        install(Path(__file__).resolve().parent, args.home.resolve())
    except (OSError, ValueError) as error:
        parser.exit(1, f"Codex 設定を配置できません: {error}\n")


def install(source, home):
    """共通設定はリンク、既存 config.toml は local プロファイルへ移動する。"""
    codex = home / ".codex"
    config = codex / "config.toml"
    local = codex / "local.config.toml"
    links = {
        config: source / "config.toml",
        codex / "AGENTS.md": source / "AGENTS.md",
        codex / "hooks.json": source / "hooks.json",
    }
    for path in sorted((source / "hooks").iterdir()):
        if path.is_file():
            links[codex / "hooks" / path.name] = path
    for path in sorted((source / "skills").iterdir()):
        if (path / "SKILL.md").is_file():
            links[home / ".agents" / "skills" / path.name] = path

    # 書き込み前に全配置先と設定の競合を確認する。
    move_config = config.exists() and not config.is_symlink()
    if move_config and (local.exists() or local.is_symlink()):
        raise ValueError(f"{config} と {local} が両方存在します。端末固有設定を整理してから再実行してください")
    for destination, target in links.items():
        for parent in destination.parents:
            if parent == home:
                break
            if parent.is_symlink():
                raise ValueError(f"配置先の親ディレクトリがリンクです: {parent}")
        if destination.is_symlink() and destination.resolve() == target.resolve():
            continue
        if destination == config and move_config and config.is_file():
            continue
        if destination.exists() or destination.is_symlink():
            raise ValueError(f"既存ファイルと衝突: {destination}。内容を確認して移動してから再実行してください")
    for path in [source / "config.toml", *([config] if move_config else []), local]:
        if path.exists():
            settings = tomllib.loads(path.read_text())
            if "sandbox_mode" in settings or "sandbox_workspace_write" in settings:
                raise ValueError(f"{path}: sandbox_mode / sandbox_workspace_write は permission profile と併用できません")

    codex.mkdir(parents=True, exist_ok=True)
    if move_config:
        config.rename(local)
        print(f"端末固有設定を移動: {config} -> {local}")
    for destination, target in links.items():
        if destination.is_symlink():
            continue
        destination.parent.mkdir(parents=True, exist_ok=True)
        destination.symlink_to(target)
        print(f"リンク: {destination} -> {target}")
    print("Codex 設定をリンクしました。次回起動時に /hooks でフックを確認・信頼してください。")
    if local.exists():
        print("端末固有設定も読む場合は codex --profile local で起動してください。")
    if (codex / "AGENTS.override.md").exists():
        print("注意: AGENTS.override.md があるため、今回の AGENTS.md は読み込まれません。")


if __name__ == "__main__":
    main()
