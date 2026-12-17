"""Lay out the mdBook source for `.#docs` (see docs.nix).

The hand-written docs keep their repo paths inside the book (README.md,
docs/*.md, modules/kubernetes/docs/*.md), so links between them work as
written and mdBook turns them into .html links. Links to anything else in the
repo become GitHub links. The option pages go under options/.
"""

import argparse
import posixpath
import re
import shutil
from pathlib import Path

parser = argparse.ArgumentParser()
parser.add_argument("--repo", required=True, help="docs source tree (repo layout)")
parser.add_argument("--options", required=True, help="dir of option pages (.md)")
parser.add_argument("--options-readme", required=True)
parser.add_argument("--out", required=True, help="the book's src/ dir")
parser.add_argument("--repo-url", required=True, help="GitHub blob URL of the repo")
parser.add_argument("--docs-order", default="")
parser.add_argument("--k8s-order", default="")
parser.add_argument("--options-order", default="")
args = parser.parse_args()

repo = Path(args.repo)
out = Path(args.out)

FENCE = re.compile(r"^\s*(`{3,}|~{3,})")
LINK = re.compile(r"\]\(([^)\s]+)\)")


def ordered(paths, order):
    """Sort paths by `order` (file stems), the rest alphabetically after."""
    rank = {name: i for i, name in enumerate(o for o in order.split(",") if o)}
    return sorted(paths, key=lambda p: (rank.get(p.stem, len(rank)), p.stem))


def prose_lines(text):
    """(line, in_code) for each line; fence lines count as code."""
    fence = ""
    for line in text.splitlines():
        m = FENCE.match(line)
        if m:
            if not fence:
                fence = m.group(1)
            elif m.group(1).startswith(fence) and line.strip() == m.group(1):
                fence = ""
            yield line, True
        else:
            yield line, bool(fence)


def title(path):
    for line, code in prose_lines(path.read_text()):
        if not code and line.startswith("# "):
            return line[2:].strip()
    return path.stem


# Every hand-written page, by its repo path
sections = [
    ("Dotfiles", ordered((repo / "docs").glob("*.md"), args.docs_order)),
    (
        "Kubernetes",
        ordered((repo / "modules/kubernetes/docs").glob("*.md"), args.k8s_order),
    ),
]
pages = {"README.md"} | {
    str(p.relative_to(repo)) for _, paths in sections for p in paths
}


def rewrite_link(target, src):
    if re.match(r"^([a-z][a-z0-9+.-]*:|#|/)", target):
        return target
    path, sep, frag = target.partition("#")
    resolved = posixpath.normpath(posixpath.join(posixpath.dirname(src), path))
    if resolved in pages:
        return target
    return f"{args.repo_url}/{resolved}{sep}{frag}"


def rewrite(src):
    """The page's text with links outside the book pointed at GitHub."""
    lines = []
    for line, code in prose_lines((repo / src).read_text()):
        if not code:
            # leave inline code spans (odd segments) alone
            parts = line.split("`")
            for i in range(0, len(parts), 2):
                parts[i] = LINK.sub(
                    lambda m: f"]({rewrite_link(m.group(1), src)})", parts[i]
                )
            line = "`".join(parts)
        lines.append(line)
    return "\n".join(lines) + "\n"


for page in sorted(pages):
    dest = out / page
    dest.parent.mkdir(parents=True, exist_ok=True)
    dest.write_text(rewrite(page))

options = ordered(Path(args.options).glob("*.md"), args.options_order)
(out / "options").mkdir(parents=True, exist_ok=True)
shutil.copy(args.options_readme, out / "options/README.md")
for p in options:
    shutil.copy(p, out / "options" / p.name)

summary = ["# Summary", "", f"[{title(repo / 'README.md')}](README.md)", ""]
for name, paths in sections:
    summary += [f"# {name}", ""]
    summary += [f"- [{title(p)}]({p.relative_to(repo)})" for p in paths]
    summary.append("")
summary += ["# Options", "", "- [Option reference](options/README.md)"]
summary += [f"  - [{title(p)}](options/{p.name})" for p in options]
(out / "SUMMARY.md").write_text("\n".join(summary) + "\n")
