#!/usr/bin/env python
# /// script
# dependencies = [
#   "mistletoe",
# ]
# ///

from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Final, Sequence

from mistletoe import Document


QUERY: Final[str] = """
query($owner:String!, $name:String!, $number:Int!) {
  repository(owner:$owner, name:$name) {
    issueOrPullRequest(number:$number) {
      __typename
      ... on Issue {
        title
        url
        number
        author { login }
        createdAt
        body
        state
        labels(first: 50) {
          nodes { name }
        }
        comments(first: 100) {
          nodes {
            author { login }
            createdAt
            body
            url
          }
        }
      }
      ... on PullRequest {
      title
      url
      number
      author { login }
      createdAt
      body
      files(first: 100) {
        nodes {
          path
          additions
          deletions
        }
      }
      comments(first: 100) {
        nodes {
          author { login }
          createdAt
          body
          url
        }
      }
      reviewThreads(first: 100) {
        nodes {
          isResolved
          isOutdated
          path
          line
          startLine
          originalLine
          comments(first: 100) {
            nodes {
              author { login }
              createdAt
              body
              url
              diffHunk
              path
              line
              originalLine
              replyTo { id }
              pullRequestReview { id }
            }
          }
        }
      }
      reviews(first: 100) {
        nodes {
          id
          author { login }
          state
          submittedAt
          createdAt
          body
          url
        }
      }
      }
    }
  }
}
"""

ITEM_URL_RE: Final[re.Pattern[str]] = re.compile(
    r"^https://github\.com/(?P<owner>[^/]+)/(?P<repo>[^/]+)/(?:pull|issues)/(?P<number>\d+)(?:[/?#].*)?$"
)
BARE_ID_RE: Final[re.Pattern[str]] = re.compile(r"^#?(?P<number>\d+)$")
REPO_RE: Final[re.Pattern[str]] = re.compile(r"^(?P<owner>[^/\s]+)/(?P<repo>[^/\s]+)$")


@dataclass(frozen=True)
class RepoRef:
    owner: str
    repo: str

    @property
    def slug(self) -> str:
        return f"{self.owner}/{self.repo}"


@dataclass(frozen=True)
class ItemRef:
    owner: str
    repo: str
    number: int


class MarkdownBuilder:
    def __init__(self) -> None:
        self.parts: list[str] = []

    def heading(self, level: int, text: str) -> None:
        self.parts.append(f"{'#' * level} {text}\n")

    def paragraph(self, text: str) -> None:
        self.parts.append(f"{text}\n")

    def bullet(self, text: str) -> None:
        self.parts.append(f"- {text}\n")

    def fenced_code(self, code: str, language: str = "") -> None:
        self.parts.append(f"```{language}\n")
        self.parts.append(code.rstrip("\n"))
        self.parts.append("\n```\n")

    def markdown_block(self, text: str) -> None:
        stripped = text.strip()
        if stripped:
            Document(stripped)
            self.parts.append(stripped)
            self.parts.append("\n")

    def blank(self) -> None:
        self.parts.append("\n")

    def build(self) -> str:
        return "".join(self.parts).rstrip() + "\n"


def run(cmd: Sequence[str]) -> str:
    result: subprocess.CompletedProcess[str] = subprocess.run(
        list(cmd),
        check=True,
        text=True,
        capture_output=True,
    )
    return result.stdout


def parse_repo(value: str) -> RepoRef:
    match = REPO_RE.match(value.strip())
    if not match:
        raise ValueError(f"Expected repository as owner/name, got: {value}")
    return RepoRef(owner=match.group("owner"), repo=match.group("repo"))


def same_repo(a: RepoRef, b: RepoRef) -> bool:
    return a.slug.lower() == b.slug.lower()


def resolve_repo(repo_arg: str | None, id_args: Sequence[str]) -> RepoRef:
    """Pick the single repository all ids belong to."""
    candidates: list[tuple[str, RepoRef]] = []
    if repo_arg:
        candidates.append(("--repo", parse_repo(repo_arg)))

    for arg in id_args:
        match = ITEM_URL_RE.match(arg.strip())
        if match:
            candidates.append(
                (arg, RepoRef(owner=match.group("owner"), repo=match.group("repo")))
            )

    if not candidates:
        return parse_repo(
            run(["gh", "repo", "view", "--json", "nameWithOwner", "-q", ".nameWithOwner"])
        )

    first_source, first_repo = candidates[0]
    for source, candidate in candidates[1:]:
        if not same_repo(first_repo, candidate):
            raise ValueError(
                f"All ids must belong to one repository: {first_source} is "
                f"{first_repo.slug}, but {source} is {candidate.slug}"
            )
    return first_repo


def parse_item_ref(arg: str, repo: RepoRef) -> ItemRef:
    """Parse a bare number, '#number' or a PR/issue URL belonging to `repo`."""
    value = arg.strip()

    bare = BARE_ID_RE.match(value)
    if bare:
        return ItemRef(repo.owner, repo.repo, int(bare.group("number")))

    url = ITEM_URL_RE.match(value)
    if url:
        url_repo = RepoRef(owner=url.group("owner"), repo=url.group("repo"))
        if not same_repo(url_repo, repo):
            raise ValueError(f"{arg} does not belong to {repo.slug}")
        return ItemRef(repo.owner, repo.repo, int(url.group("number")))

    raise ValueError(f"Unsupported PR/issue id or URL: {arg}")


def fetch_item(ref: ItemRef) -> dict[str, Any] | None:
    """Fetch an issue or PR. The result's `__typename` is 'Issue' or 'PullRequest'."""
    out = run(
        [
            "gh",
            "api",
            "graphql",
            "-F",
            f"owner={ref.owner}",
            "-F",
            f"name={ref.repo}",
            "-F",
            f"number={ref.number}",
            "-f",
            f"query={QUERY}",
        ]
    )
    data = json.loads(out)
    item = data["data"]["repository"]["issueOrPullRequest"]
    return item if isinstance(item, dict) else None


def gh_pr_diff(ref: ItemRef) -> str:
    return run(
        ["gh", "pr", "diff", str(ref.number), "--repo", f"{ref.owner}/{ref.repo}"]
    )


def normalize_title(title: str) -> str:
    return re.sub(r"[^a-z0-9]+", "_", title.lower()).strip("_")


def auto_file_stem(item: dict[str, Any]) -> str:
    prefix = "PR" if item["__typename"] == "PullRequest" else "issue"
    stem = f"{prefix}_{item['number']}"
    title = normalize_title(text(item.get("title")))
    return f"{stem}_{title}" if title else stem


def text(value: str | None) -> str:
    return value or ""


def author_name(node: dict[str, Any]) -> str:
    author = node.get("author")
    if isinstance(author, dict) and author.get("login"):
        return f"@{author['login']}"
    return "unknown"


def node_timestamp(node: dict[str, Any]) -> str:
    for key in ("submittedAt", "createdAt"):
        value = node.get(key)
        if value:
            return str(value)
    return ""


def thread_timestamp(thread: dict[str, Any]) -> str:
    timestamps = [
        str(c["createdAt"])
        for c in thread.get("comments", {}).get("nodes", [])
        if c.get("createdAt")
    ]
    return min(timestamps) if timestamps else ""


def format_thread_location(thread: dict[str, Any]) -> str:
    if thread.get("startLine") is not None and thread.get("line") is not None:
        return f" lines {thread['startLine']}-{thread['line']}"
    if thread.get("line") is not None:
        return f" line {thread['line']}"
    if thread.get("originalLine") is not None:
        return f" original line {thread['originalLine']}"
    return ""


def format_comment_location(comment: dict[str, Any], fallback_path: str) -> str:
    path = comment.get("path") or fallback_path
    if comment.get("line") is not None:
        return f"`{path}` line {comment['line']}"
    if comment.get("originalLine") is not None:
        return f"`{path}` original line {comment['originalLine']}"
    return f"`{path}`"


def parse_bool(value: str) -> bool:
    normalized = value.strip().lower()
    if normalized in {"true", "t", "1", "yes", "y"}:
        return True
    if normalized in {"false", "f", "0", "no", "n"}:
        return False
    raise argparse.ArgumentTypeError(f"Expected true/false, got: {value}")


def normalize_comment_headings(markdown_text: str, target_level: int = 6) -> str:
    """Rewrite headings inside comment/review markdown to a fixed level."""
    if not markdown_text.strip():
        return markdown_text

    atx_re = re.compile(r"^(\s{0,3})#{1,6}\s+(.*?)(\s+#+\s*)?$")
    setext_re = re.compile(r"^\s{0,3}(=+|-+)\s*$")
    fence_re = re.compile(r"^\s{0,3}(```+|~~~+)")

    lines = markdown_text.splitlines()
    out: list[str] = []
    in_fence = False
    i = 0

    while i < len(lines):
        line = lines[i]

        if fence_re.match(line):
            in_fence = not in_fence
            out.append(line)
            i += 1
            continue

        if in_fence:
            out.append(line)
            i += 1
            continue

        # Setext headings:
        # Title
        # -----
        if i + 1 < len(lines) and lines[i].strip() and setext_re.match(lines[i + 1]):
            out.append(f"{'#' * target_level} {lines[i].strip()}")
            i += 2
            continue

        # ATX headings: ### title
        m = atx_re.match(line)
        if m:
            indent = m.group(1)
            title = m.group(2).strip()
            if title:
                out.append(f"{indent}{'#' * target_level} {title}")
            else:
                out.append(line)
            i += 1
            continue

        out.append(line)
        i += 1

    return "\n".join(out)


def render_review(md: MarkdownBuilder, review: dict[str, Any]) -> None:
    ts = node_timestamp(review)
    md.heading(
        3,
        f"Review by {author_name(review)} — {review['state']} — {ts}",
    )
    review_body = text(review.get("body"))
    if review_body.strip():
        md.markdown_block(normalize_comment_headings(review_body, target_level=6))
    else:
        md.paragraph("_No summary body (state-only review)_")
    md.paragraph(f"Source: {review['url']}")
    md.blank()


def trim_diff_hunk(diff_hunk: str, context: int = 3) -> str:
    """Keep only the last `context`+1 lines of a diffHunk."""
    lines = diff_hunk.splitlines()
    if not lines:
        return diff_hunk

    header = lines[0] if lines[0].startswith("@@") else None
    body = lines[1:] if header else lines

    kept = body[-(context + 1) :]
    result = ([header] if header else []) + kept
    return "\n".join(result)


def render_thread(md: MarkdownBuilder, level: int, thread: dict[str, Any]) -> None:
    clarify = ""
    if thread.get("isResolved"):
        clarify += " resolved"

    if thread.get("isOutdated"):
        clarify += " outdated"

    clarify = clarify.strip()
    if clarify:
        clarify = f" ({clarify})"

    md.heading(
        level,
        f"Thread{clarify}: `{thread['path']}`{format_thread_location(thread)}",
    )
    md.blank()

    thread_comments: list[dict[str, Any]] = list(
        thread.get("comments", {}).get("nodes", [])
    )
    if not thread_comments:
        md.paragraph("_No inline comments_")
        md.blank()
        return

    # Preserve reply-chain order.
    thread_comments.sort(key=lambda c: str(c.get("createdAt") or ""))

    for index, comment in enumerate(thread_comments):
        label = "Comment" if index == 0 else "Reply"
        md.heading(
            level + 1,
            f"{label} by {author_name(comment)} — {comment['createdAt']} — "
            f"{format_comment_location(comment, thread['path'])}",
        )

        if index == 0:
            diff_hunk = text(comment.get("diffHunk"))
            if diff_hunk.strip():
                md.fenced_code(trim_diff_hunk(diff_hunk), "diff")

        comment_body = text(comment.get("body"))
        if comment_body.strip():
            md.markdown_block(normalize_comment_headings(comment_body, target_level=6))
        else:
            md.paragraph("_Empty inline comment_")

        md.paragraph(f"Source: {comment['url']}")
        md.blank()


def render_general_comment(md: MarkdownBuilder, comment: dict[str, Any]) -> None:
    md.heading(
        3,
        f"Comment by {author_name(comment)} — {comment['createdAt']}",
    )
    comment_body = text(comment.get("body"))
    if comment_body.strip():
        md.markdown_block(normalize_comment_headings(comment_body, target_level=6))
    else:
        md.paragraph("_Empty_")
    md.paragraph(f"Source: {comment['url']}")
    md.blank()


def render_item_header(md: MarkdownBuilder, label: str, item: dict[str, Any]) -> None:
    md.heading(1, f"{label} #{item['number']}: {item['title']}")
    md.bullet(f"URL: {item['url']}")
    md.bullet(f"Author: {author_name(item)}")
    md.bullet(f"Created: {item['createdAt']}")


def render_description(md: MarkdownBuilder, item: dict[str, Any]) -> None:
    md.heading(2, "Description")
    body = text(item.get("body"))
    if body.strip():
        md.markdown_block(body)
    else:
        md.paragraph("_No description_")
    md.blank()


def build_issue_markdown(issue: dict[str, Any]) -> str:
    md = MarkdownBuilder()

    render_item_header(md, "Issue", issue)
    if issue.get("state"):
        md.bullet(f"State: {issue['state']}")
    labels = [
        str(label["name"])
        for label in (issue.get("labels") or {}).get("nodes", [])
        if label.get("name")
    ]
    if labels:
        md.bullet("Labels: " + ", ".join(f"`{label}`" for label in labels))
    md.blank()

    render_description(md, issue)

    md.heading(2, "Conversation (chronological)")
    comments: list[dict[str, Any]] = issue.get("comments", {}).get("nodes", [])
    if not comments:
        md.paragraph("_None_")
    for comment in sorted(comments, key=node_timestamp):
        render_general_comment(md, comment)

    return md.build()


def build_pr_markdown(
    pr: dict[str, Any],
    include_resolved: bool = True,
    include_outdated: bool = True,
) -> str:
    md = MarkdownBuilder()

    render_item_header(md, "PR", pr)
    md.blank()

    render_description(md, pr)

    md.heading(2, "Changed Files")
    files: list[dict[str, Any]] = pr.get("files", {}).get("nodes", [])
    if not files:
        md.paragraph("_None_")
    else:
        for file_node in files:
            md.bullet(
                f"`{file_node['path']}` (+{file_node['additions']} / -{file_node['deletions']})"
            )
    md.blank()

    md.heading(2, "Conversation (chronological)")

    comments: list[dict[str, Any]] = pr.get("comments", {}).get("nodes", [])
    reviews: list[dict[str, Any]] = pr.get("reviews", {}).get("nodes", [])
    all_threads: list[dict[str, Any]] = pr.get("reviewThreads", {}).get("nodes", [])

    threads = [
        thread
        for thread in all_threads
        if (include_resolved or not thread.get("isResolved"))
        and (include_outdated or not thread.get("isOutdated"))
    ]

    review_ids = {review["id"] for review in reviews}

    def thread_review_id(thread: dict[str, Any]) -> str | None:
        """Associate a thread with the review that created its first comment."""
        thread_comments = sorted(
            thread.get("comments", {}).get("nodes", []),
            key=lambda comment: str(comment.get("createdAt") or ""),
        )
        if not thread_comments:
            return None

        review = thread_comments[0].get("pullRequestReview")
        review_id = review.get("id") if isinstance(review, dict) else None
        return review_id if review_id in review_ids else None

    threads_by_review: dict[str, list[dict[str, Any]]] = {}
    standalone_threads: list[dict[str, Any]] = []

    for thread in threads:
        review_id = thread_review_id(thread)
        if review_id is None:
            standalone_threads.append(thread)
        else:
            threads_by_review.setdefault(review_id, []).append(thread)

    for child_threads in threads_by_review.values():
        child_threads.sort(key=thread_timestamp)

    # A review and its inline threads form one timeline entry. Threads without
    # a matching review appear as their own entries alongside general comments.
    events: list[tuple[str, int, int, str, dict[str, Any]]] = []

    for index, comment in enumerate(comments):
        events.append(
            (node_timestamp(comment), 0, index, "comment", comment)
        )

    for index, review in enumerate(reviews):
        events.append(
            (node_timestamp(review), 1, index, "review", review)
        )

    for index, thread in enumerate(standalone_threads):
        events.append(
            (thread_timestamp(thread), 2, index, "thread", thread)
        )

    if not events:
        md.paragraph("_None_")

    for _timestamp, _kind_order, _index, kind, item in sorted(
        events, key=lambda event: event[:3]
    ):
        if kind == "comment":
            render_general_comment(md, item)

        elif kind == "review":
            render_review(md, item)
            for thread in threads_by_review.get(item["id"], []):
                render_thread(md, 4, thread)

        else:
            render_thread(md, 3, item)

    return md.build()

def main() -> None:
    parser = argparse.ArgumentParser(
        description=(
            "Export GitHub pull requests and issues of one repository to Markdown."
        ),
    )
    parser.add_argument(
        "ids",
        nargs="+",
        metavar="ID_OR_URL",
        help=(
            "PR/issue numbers (123 or #123) and/or full PR/issue URLs; "
            "PRs and issues may be mixed"
        ),
    )
    parser.add_argument(
        "--repo",
        metavar="OWNER/NAME",
        default=None,
        help=(
            "Repository for bare numbers. Defaults to the repository of the given "
            "URLs, or of the current directory (via `gh repo view`)."
        ),
    )
    parser.add_argument(
        "--diff",
        action="store_true",
        help="Also save the diff of each PR next to its Markdown file (.diff).",
    )
    parser.add_argument(
        "-o",
        "--output",
        type=Path,
        default=None,
        help=(
            "Output file path for a single item, or output directory for several "
            "items. If omitted, files are named PR_<id>_<title>.md / "
            "issue_<id>_<title>.md in the current directory."
        ),
    )
    parser.add_argument(
        "--resolved",
        type=parse_bool,
        default=True,
        metavar="true/false",
        help="Include resolved review threads (default: true).",
    )
    parser.add_argument(
        "--outdated",
        type=parse_bool,
        default=True,
        metavar="true/false",
        help="Include outdated review threads (default: true).",
    )

    args = parser.parse_args()

    try:
        repo = resolve_repo(args.repo, args.ids)
        refs: list[ItemRef] = []
        for arg in args.ids:
            ref = parse_item_ref(arg, repo)
            if ref not in refs:
                refs.append(ref)
    except subprocess.CalledProcessError as exc:
        print(exc.stderr, file=sys.stderr)
        sys.exit(exc.returncode)
    except ValueError as exc:
        print(str(exc), file=sys.stderr)
        sys.exit(1)

    # A single item with -o that is not an existing directory is a file path.
    explicit_file: Path | None = None
    output_dir = Path.cwd()
    if args.output is not None:
        if len(refs) == 1 and not args.output.is_dir():
            explicit_file = args.output
        else:
            output_dir = args.output

    failed = False
    for ref in refs:
        label = f"{repo.slug}#{ref.number}"
        try:
            item = fetch_item(ref)
            if item is None:
                raise ValueError(f"{label}: no issue or pull request found")

            is_pr = item["__typename"] == "PullRequest"
            if is_pr:
                markdown = build_pr_markdown(
                    item,
                    include_resolved=args.resolved,
                    include_outdated=args.outdated,
                )
            else:
                markdown = build_issue_markdown(item)

            if explicit_file is not None:
                output_path = explicit_file
            else:
                output_dir.mkdir(parents=True, exist_ok=True)
                output_path = output_dir / f"{auto_file_stem(item)}.md"

            output_path.parent.mkdir(parents=True, exist_ok=True)
            output_path.write_text(markdown, encoding="utf-8")
            print(f"Wrote {output_path}")

            if args.diff and is_pr:
                diff_path = output_path.with_suffix(".diff")
                diff_path.write_text(gh_pr_diff(ref), encoding="utf-8")
                print(f"Wrote {diff_path}")
        except subprocess.CalledProcessError as exc:
            print(f"{label}: {exc.stderr}", file=sys.stderr)
            failed = True
        except Exception as exc:
            print(str(exc), file=sys.stderr)
            failed = True

    if failed:
        sys.exit(1)


if __name__ == "__main__":
    main()
