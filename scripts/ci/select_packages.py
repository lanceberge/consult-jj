import json
import os
import subprocess
from pathlib import Path


INTEGRATIONS = {
    "consult-jj-embark": "29.1",
    "consult-jj-gh-pr": "29.4",
    "consult-jj-diff-hl": "29.1",
}


def changed_paths(event):
    if "pull_request" in event:
        pr = event["pull_request"]
        head = pr["head"]["sha"]
        revisions = f"{pr['base']['sha']}...{head}"
        return git_paths("diff", "--no-renames", revisions, "--")

    head = event["after"]
    base = event["before"]
    if base == "0" * 40:
        default = event["repository"]["default_branch"]
        if event["ref"] == f"refs/heads/{default}":
            return git_paths("ls-tree", "-r", head)
        common = subprocess.run(
            ["git", "merge-base", f"origin/{default}", head], stdout=subprocess.PIPE
        )
        if common.returncode == 1:
            return git_paths("ls-tree", "-r", head)
        common.check_returncode()
        base = common.stdout.strip()
    else:
        exists = subprocess.run(
            ["git", "rev-parse", "--verify", "--quiet", f"{base}^{{commit}}"],
            stdout=subprocess.DEVNULL,
        )
        if exists.returncode:
            subprocess.run(["git", "fetch", "--no-tags", "origin", base], check=True)
    return git_paths("diff", "--no-renames", base, head, "--")


def git_paths(command, *args):
    paths = subprocess.check_output(["git", command, "--name-only", "-z", *args])
    return os.fsdecode(paths).split("\0")


def select_packages(paths):
    packages = [
        {"package": "consult-jj", "file": "consult-jj.el", "emacs_version": "29.1"}
    ]
    for name, version in INTEGRATIONS.items():
        file = f"integrations/{name}.el"
        if file in paths:
            packages.append({"package": name, "file": file, "emacs_version": version})
    return packages


if __name__ == "__main__":
    event = json.loads(Path(os.environ["GITHUB_EVENT_PATH"]).read_text())
    packages = select_packages(changed_paths(event))
    with open(os.environ["GITHUB_OUTPUT"], "a") as output:
        print(f"packages={json.dumps(packages)}", file=output)
