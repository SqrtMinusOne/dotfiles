#!/usr/bin/python3
"""Manage Nextcloud Desktop folder connections and print commands for the Org index."""

import argparse
import hashlib
import json
import os
import shlex
import subprocess
import sys
from dataclasses import dataclass
from pathlib import Path, PurePosixPath

from PyQt6.QtCore import QIODevice, QSaveFile, QSettings, QUrl

CONFIG = Path.home() / ".config/Nextcloud/nextcloud.cfg"
GROUPS = ("Folders", "Multifolders", "FoldersWithPlaceholders")


def local_path(path):
    if not path or not os.path.isabs(path):
        raise ValueError(f"Expected an absolute local path, got {path!r}")
    return Path(os.path.normpath(path))


def target_path(path):
    target = PurePosixPath("/" + path.lstrip("/"))
    if ".." in target.parts:
        raise ValueError(f"Invalid target path: {path!r}")
    return str(target)


def journal_name(settings, account, target):
    # SyncJournalDb::makeDbName in nextcloud/desktop, src/common/syncjournaldb.cpp.
    # Account::credentialSetting uses the authentication type as its prefix.
    auth = settings.value(account + "/authType")
    user = settings.value(f"{account}/{auth}_user", settings.value(account + "/user"))
    url = QUrl(settings.value(account + "/url", ""))
    if not user or not url.isValid() or not url.host():
        raise ValueError(f"Missing username or invalid server URL in {account}")
    key = f"{user}@{url.toString()}:{target}".encode("utf-8")
    digest = hashlib.md5(key, usedforsecurity=False).hexdigest()[:12]
    return f".sync_{digest}.db"


def check_stopped():
    status = subprocess.run(
        ["pgrep", "-u", str(os.getuid()), "-x", "nextcloud"],
        stdout=subprocess.DEVNULL,
    ).returncode
    if status == 0:
        raise ValueError("Quit Nextcloud before changing sync connections.")
    if status != 1:
        raise ValueError("Could not check whether Nextcloud is running.")


def backup(path):
    # Keep the snapshot from before the first command in a batch.
    dest = path.with_name(path.name + ".bak")
    if dest.exists():
        return
    data = path.read_bytes()
    file = QSaveFile(str(dest))
    if not (
        file.open(QIODevice.OpenModeFlag.WriteOnly)
        and file.write(data) == len(data)
        and file.commit()
    ):
        raise OSError(f"Cannot back up {path}: {file.errorString()}")


@dataclass
class Folder:
    key: str
    target: str
    paused: bool


class Connections:
    def __init__(self, config, account):
        self.path = config.resolve(strict=True)
        self.settings = s = QSettings(str(self.path), QSettings.Format.IniFormat)
        s.setAtomicSyncRequired(True)
        self.account = f"Accounts/{account}"
        self.folders = {}
        self.aliases = set()
        self.roots = set()
        self.targets = set()

        s.beginGroup("Accounts")
        accounts = s.childGroups()
        s.endGroup()
        if str(account) not in accounts:
            raise ValueError(f"No account {account} in {self.path}")

        # The client allocates aliases across all accounts and folder groups.
        for owner in accounts:
            for group in GROUPS:
                prefix = f"Accounts/{owner}/{group}"
                s.beginGroup(prefix)
                aliases = s.childGroups()
                s.endGroup()
                self.aliases.update(aliases)
                for alias in aliases:
                    key = f"{prefix}/{alias}"
                    local = local_path(s.value(key + "/localPath"))
                    self.roots.add(local.resolve())
                    if owner != str(account):
                        continue
                    if local in self.folders or not s.contains(key + "/targetPath"):
                        raise ValueError(f"Duplicate or incomplete connection at {key}")
                    target = target_path(s.value(key + "/targetPath"))
                    paused = s.value(key + "/paused", False, type=bool)
                    self.folders[local] = Folder(key, target, paused)
                    self.targets.add(target)
        self.check_status()

    def check_status(self):
        if self.settings.status() != QSettings.Status.NoError:
            raise OSError(f"Cannot read or write {self.path}: {self.settings.status().name}")

    def listing(self):
        return [
            dict(
                localPath=os.path.join(local, ""),
                targetPath=folder.target,
                paused=folder.paused,
                journalPath=self.settings.value(folder.key + "/journalPath"),
            )
            for local, folder in self.folders.items()
        ]

    def validate_pair(self, local, target, pending=()):
        """Return the canonical root for a new pair, or None for an existing match."""
        folder = self.folders.get(local)
        if folder:
            if folder.target != target:
                raise ValueError(f"{local} already syncs to {folder.target}, expected {target}")
            return None
        root = local.resolve()
        for other in self.roots.union(pending):
            if root.is_relative_to(other) or other.is_relative_to(root):
                raise ValueError(f"Overlapping sync folders: {local} and {other}")
        if target in self.targets:
            raise ValueError(f"Another connection already uses {target}")
        return root

    def edit(self, action, local, target=None):
        if action == "add":
            if self.validate_pair(local, target) is None:
                return
            alias = 1
            while str(alias) in self.aliases:
                alias += 1
            key = f"{self.account}/Folders/{alias}"
            values = dict(
                localPath=os.path.join(local, ""),
                targetPath=target,
                journalPath=journal_name(self.settings, self.account, target),
                paused=False,
                ignoreHiddenFiles=False,
                virtualFilesMode="off",
                version=2,
            )
        else:
            folder = self.folders.get(local)
            if not folder:
                raise ValueError(f"No connection for {local}")
            key = folder.key
            if action != "delete":
                paused = action == "pause"
                if folder.paused == paused:
                    return
                values = {"paused": paused}

        if action in ("add", "unpause") and not local.is_dir():
            raise ValueError(f"Local directory does not exist: {local}")
        check_stopped()
        backup(self.path)
        if action == "delete":
            self.settings.remove(key)
        else:
            for name, value in values.items():
                self.settings.setValue(f"{key}/{name}", value)
        self.settings.sync()
        self.check_status()

    def plan(self, root, paths, script):
        wanted = dict.fromkeys(paths)  # Preserve index order.
        pending = set()
        commands = []
        for local in wanted:
            if local == root or not local.is_relative_to(root):
                raise ValueError(f"{local} must be inside {root}")
            target = target_path(str(local.relative_to(root)))
            new_root = self.validate_pair(local, target, pending)
            if new_root is not None:
                pending.add(new_root)
                journal_name(self.settings, self.account, target)  # Validate before mkdir.
                mkdir = shlex.join(["rclone", "mkdir", "nextcloud:" + target])
                add = shlex.join([*script, "add", str(local), target])
                commands.append(f"{mkdir} && {add}")
            elif self.folders[local].paused:
                commands.append(shlex.join([*script, "unpause", str(local)]))
        for local, folder in self.folders.items():
            if local not in wanted and not folder.paused:
                commands.append(shlex.join([*script, "pause", str(local)]))
        if commands:
            commands.insert(0, shlex.join([*script, "check"]))
        # Emacs reads one command per line and runs the preview with bash -x.
        if any("\n" in cmd or "\r" in cmd for cmd in commands):
            raise ValueError("Cannot display paths with line breaks in the command buffer")
        return [cmd + " || exit $?" for cmd in commands]


def main():
    os.umask(0o077)  # Keep the config backup private.
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--config", type=Path, help=f"settings file (default: {CONFIG})")
    parser.add_argument("--account", type=int, default=0, help="account number (default: 0)")
    sub = parser.add_subparsers(dest="action", required=True)
    sub.add_parser("list", help="print the account's connections as JSON")
    sub.add_parser("check", help="check the config and require a stopped client")
    plan = sub.add_parser("plan", help="print Bash commands for the desired local folders")
    plan.add_argument("--root", type=local_path, default=Path.home())
    plan.add_argument("paths", type=local_path, nargs="*")
    add = sub.add_parser("add", help="register an existing local and remote folder pair")
    add.add_argument("local", type=local_path)
    add.add_argument("target", type=target_path)
    for action in ("pause", "unpause", "delete"):
        sub.add_parser(action, help=f"{action} the connection only").add_argument(
            "local", type=local_path
        )
    args = parser.parse_args()

    try:
        config = Connections(args.config or CONFIG, args.account)
        if args.action == "list":
            print(json.dumps(config.listing(), ensure_ascii=False, indent=2))
        elif args.action == "check":
            check_stopped()
        elif args.action == "plan":
            script = [sys.executable, str(Path(__file__).absolute())]
            if args.config:
                script.extend(["--config", str(config.path)])
            if args.account:
                script.extend(["--account", str(args.account)])
            for command in config.plan(args.root, args.paths, script):
                print(command)
        else:
            config.edit(args.action, args.local, getattr(args, "target", None))
    except (OSError, ValueError) as exc:
        parser.exit(1, f"nextcloud_sync: {exc}\n")


if __name__ == "__main__":
    main()
