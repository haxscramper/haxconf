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
    pullRequest(number:$number) {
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
"""


@dataclass(frozen=True)
class PullRequestRef:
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


def parse_pr_url(url: str) -> PullRequestRef:
    match = re.match(
        r"^https://github\.com/(?P<owner>[^/]+)/(?P<repo>[^/]+)/pull/(?P<number>\d+)(?:/.*)?$",
        url.strip(),
    )
    if not match:
        raise ValueError(f"Unsupported PR URL: {url}")

    return PullRequestRef(
        owner=match.group("owner"),
        repo=match.group("repo"),
        number=int(match.group("number")),
    )


def gh_graphql(owner: str, name: str, pr_number: int) -> dict[str, Any]:
    out = run(
        [
            "gh",
            "api",
            "graphql",
            "-F",
            f"owner={owner}",
            "-F",
            f"name={name}",
            "-F",
            f"number={pr_number}",
            "-f",
            f"query={QUERY}",
        ]
    )
    return json.loads(out)


def gh_pr_diff(pr_url: str) -> str:
    return run(["gh", "pr", "diff", pr_url])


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


def build_markdown(
    pr: dict[str, Any],
    include_resolved: bool = True,
    include_outdated: bool = True,
) -> str:
    md = MarkdownBuilder()

    md.heading(1, f"PR #{pr['number']}: {pr['title']}")
    md.bullet(f"URL: {pr['url']}")
    md.bullet(f"Author: {author_name(pr)}")
    md.bullet(f"Created: {pr['createdAt']}")
    md.blank()

    md.heading(2, "Description")
    body = text(pr.get("body"))
    if body.strip():
        md.markdown_block(body)
    else:
        md.paragraph("_No description_")
    md.blank()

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
            md.heading(
                3,
                f"Comment by {author_name(item)} — {item['createdAt']}",
            )
            comment_body = text(item.get("body"))
            if comment_body.strip():
                md.markdown_block(
                    normalize_comment_headings(comment_body, target_level=6)
                )
            else:
                md.paragraph("_Empty_")
            md.paragraph(f"Source: {item['url']}")
            md.blank()

        elif kind == "review":
            render_review(md, item)
            for thread in threads_by_review.get(item["id"], []):
                render_thread(md, 4, thread)

        else:
            render_thread(md, 3, item)

    return md.build()

def main() -> None:
    parser = argparse.ArgumentParser(
        description="Export a GitHub PR discussion to Markdown.",
    )
    parser.add_argument(
        "pr_url",
        help="Full GitHub pull request URL",
    )
    parser.add_argument(
        "-o",
        "--output",
        type=Path,
        default=None,
        help="Output file path",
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
        ref = parse_pr_url(args.pr_url)
        data = gh_graphql(ref.owner, ref.repo, ref.number)
        pr: dict[str, Any] = data["data"]["repository"]["pullRequest"]
    except subprocess.CalledProcessError as exc:
        print(exc.stderr, file=sys.stderr)
        sys.exit(exc.returncode)
    except Exception as exc:
        print(str(exc), file=sys.stderr)
        sys.exit(1)

    output_path = args.output or Path(
        f"{ref.owner}-{ref.repo}-pr-{ref.number}-discussion.md"
    )

    markdown = build_markdown(
        pr,
        include_resolved=args.resolved,
        include_outdated=args.outdated,
    )
    output_path.write_text(markdown, encoding="utf-8")
    print(f"Wrote {output_path}")


if __name__ == "__main__":
    main()
