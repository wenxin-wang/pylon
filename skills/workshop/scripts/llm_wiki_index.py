#!/usr/bin/env python3
"""Print the index of a workshop's llm-wiki: each page's name and description.

Reads the frontmatter of every `llm-wiki/*.md` page at the root of the current
git repo and prints it grouped by category. Only reads; standard library only,
since SessionStart hooks run it where packages may not be installable.

Problems are printed as `! ...` lines and the exit status stays 0: Claude Code
and Codex drop the whole stdout of a SessionStart hook that fails, so a nonzero
exit would hide the index and the problems with it. `--check` exits 1 on
problems, for checks outside hooks.
"""

import argparse
import os
import sys
from pathlib import Path

# Both tools cut SessionStart context at about 10,000 characters or bytes; stay
# under that with room to spare. Problems get their own share so a broken wiki
# can't push the index out.
MAX_FRONTMATTER = 64 * 1024
MAX_BYTES = 9000
MAX_PROBLEM_BYTES = 1500


class BadPage(Exception):
    pass


def size(line):
    return len(line.encode("utf-8", "backslashreplace")) + 1


def fit(lines, budget, what):
    """As many lines as fit in budget bytes, then "... and N more <what>"."""
    out, used = [], 0
    for i, line in enumerate(lines):
        more = f"... and {len(lines) - i} more {what}"
        if used + size(line) + (size(more) if i < len(lines) - 1 else 0) > budget:
            return out + [more]
        out.append(line)
        used += size(line)
    return out


def frontmatter(text):
    """The page's frontmatter as {key: value}; list values become lists.

    Accepts the subset pages use: `key: value` on one line, `key:` followed by
    `- item` lines (indented or not), and `#` comments. Anything else is an
    error rather than a guess.
    """
    lines = text.splitlines()
    if not lines or lines[0].strip() != "---":
        raise BadPage("no frontmatter")
    fields, key = {}, None
    for n, line in enumerate(lines[1:], start=2):
        stripped = line.strip()
        if stripped == "---":
            return fields
        if stripped.startswith("#"):
            continue
        if stripped.startswith("- ") or stripped == "-":
            if key is None or not isinstance(fields[key], list):
                raise BadPage(f"line {n}: list item outside a list")
            fields[key].append(stripped[1:].strip())
            continue
        if line[:1] in (" ", "\t"):
            raise BadPage(f"line {n}: wrapped or nested value; keep values on one line")
        name, sep, value = line.partition(":")
        name, value = name.strip(), value.strip()
        if not sep or not name or " " in name:
            raise BadPage(f"line {n}: not a `key: value` line")
        if value[:1] in (">", "|"):
            raise BadPage(f"line {n}: block scalars are not supported; keep values on one line")
        if name in fields:
            raise BadPage(f"line {n}: repeated key {name!r}")
        key = name
        fields[key] = value if value else []
    raise BadPage("frontmatter not closed")


def read_page(entry):
    """(category, description) of one directory entry; raises BadPage or OSError."""
    if not entry.is_file(follow_symlinks=False):
        raise BadPage("not a regular file")
    # OpenCode requests the index on every turn. Do not read the page body.
    header = bytearray()
    with open(entry.path, "rb") as f:
        while line := f.readline(MAX_FRONTMATTER + 1 - len(header)):
            first = not header
            header.extend(line)
            if len(header) > MAX_FRONTMATTER:
                raise BadPage("frontmatter exceeds 64 KiB")
            if first:
                if line.strip() != b"---":
                    raise BadPage("no frontmatter")
            elif line.strip() == b"---":
                break
    fields = frontmatter(header.decode("utf-8"))
    description = fields.get("description")
    if not description or not isinstance(description, str):
        raise BadPage("no description")
    category = fields.get("category") or "uncategorized"
    if not isinstance(category, str):
        raise BadPage("category must be one value, not a list")
    return category, description


def read_pages(wiki):
    """[(name, category, description)] and [problem lines]; raises OSError if wiki is unreadable."""
    pages, problems = [], []
    for entry in sorted(os.scandir(wiki), key=lambda e: e.name):
        name = entry.name
        if name.startswith((".", "#")):
            continue  # editor lock and backup files
        try:
            if entry.is_symlink():
                raise BadPage("not a regular file")
            if entry.is_dir(follow_symlinks=False):
                if name != "raw":
                    problems.append(f"{name}/: pages must be flat; this directory is not indexed")
                continue
            if not name.endswith(".md"):
                continue
            category, description = read_page(entry)
        except BadPage as e:
            problems.append(f"{name}: {e}")
            continue
        except UnicodeDecodeError:
            problems.append(f"{name}: not UTF-8")
            continue
        except OSError as e:
            problems.append(f"{name}: cannot read: {e.strerror}")
            continue
        pages.append((name[:-3], category, description))
    return pages, problems


def render(wiki, pages, problems, category=None, max_bytes=MAX_BYTES, all_problems=False,
           categories=False):
    groups = {}
    for name, cat, desc in pages:
        groups.setdefault(cat, []).append((name, desc))
    shown = [f"! {p}" for p in problems]
    if not all_problems:  # --check runs outside hooks and lists every problem
        shown = fit(shown, min(MAX_PROBLEM_BYTES, max_bytes // 3), "problems")
    counts = [f"- {cat}: {len(items)}" for cat, items in sorted(groups.items())]
    if categories:
        # Explicit requests (--categories, --category) are never collapsed.
        return [f"llm-wiki index: {len(pages)} pages in {len(groups)} categories, "
                f"list one with --category <name>", *shown, *counts]
    if category is not None:
        if category not in groups:
            return shown + [f"! no category {category!r}; categories: {', '.join(sorted(groups))}"]
        items = groups[category]
        return [f"llm-wiki index: {len(items)} pages in category {category!r}, "
                f"read {wiki}/<name>.md for details", *shown, f"## {category}",
                *[f"- {name}: {desc}" for name, desc in items]]
    header = f"llm-wiki index: {len(pages)} pages, read {wiki}/<name>.md for details"
    body = []
    for cat, items in sorted(groups.items()):
        body.append(f"## {cat}")
        body += [f"- {name}: {desc}" for name, desc in items]
    budget = max_bytes - size(header) - sum(size(line) for line in shown)
    if sum(size(line) for line in body) > budget:
        header = (f"llm-wiki index: {len(pages)} pages in {wiki}/, too many to list; "
                  f"list categories with --categories, one with --category <name>")
        budget = max_bytes - size(header) - sum(size(line) for line in shown)
        body = fit(counts, budget, "categories (see --categories)")
    return [header, *shown, *body]


def repo_root(start):
    """The nearest directory upward that has `.git`, or None outside a repo."""
    for d in [start, *start.parents]:
        if (d / ".git").exists():
            return d
    return None


def main(argv=None, *, max_bytes=MAX_BYTES):
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("wiki", nargs="?", type=Path,
                        help="the llm-wiki directory (default: llm-wiki/ at the root of the current repo)")
    which = parser.add_mutually_exclusive_group()
    which.add_argument("--category", help="list only this category, never collapsed")
    which.add_argument("--categories", action="store_true",
                       help="list every category and its page count, never collapsed")
    parser.add_argument("--check", action="store_true", help="exit 1 if anything is wrong")
    args = parser.parse_args(argv)
    # File names that aren't valid UTF-8 must not crash the output.
    if hasattr(sys.stdout, "reconfigure"):
        sys.stdout.reconfigure(errors="backslashreplace")

    def emit(text):
        # A long path can exceed the remaining space even without any pages.
        if max_bytes < MAX_BYTES and size(text) > max_bytes:
            text = "! llm-wiki index too long. Run llm_wiki_index.py separately."
        print(text)

    wiki = args.wiki
    try:
        if wiki is None:
            root = repo_root(Path.cwd())
            if root is None:
                return 0
            wiki = root / "llm-wiki"
            if wiki.is_symlink():
                emit(f"! {wiki}: cannot read a symlink as the automatic wiki root")
                return 1 if args.check else 0
        pages, problems = read_pages(wiki)
    except (FileNotFoundError, NotADirectoryError):
        # No llm-wiki is normal, not a problem. The default path is what hooks use,
        # so it prints nothing; a given path says so, or a typo would look like an
        # empty wiki.
        if args.wiki is not None:
            print(f"llm-wiki: nothing at {wiki}")
        return 0
    except OSError as e:
        emit(f"! {wiki or 'llm-wiki'}: cannot read: {e.strerror}")
        return 1 if args.check else 0
    lines = render(wiki, pages, problems, args.category, max_bytes, all_problems=args.check,
                   categories=args.categories)
    emit("\n".join(lines))
    return 1 if args.check and problems else 0


if __name__ == "__main__":
    sys.exit(main())
