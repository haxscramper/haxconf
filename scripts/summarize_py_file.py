#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.13"
# dependencies = ["beartype", "plumbum"]
# ///
"""Extract a Python API summary, optionally filtering by an editor selection."""

import argparse
import ast
from pathlib import Path

import plumbum
from beartype import beartype


@beartype
def _is_private(name: str) -> bool:
    return name.startswith("_")


@beartype
def _is_private_target(target: ast.expr) -> bool:
    match target:
        case ast.Name(id=name):
            return _is_private(name)
        case ast.Attribute(attr=name):
            return _is_private(name)
        case ast.Starred(value=value):
            return _is_private_target(value)
        case ast.Tuple(elts=elements) | ast.List(elts=elements):
            return any(_is_private_target(element) for element in elements)
        case _:
            return False


@beartype
def _public_targets(target: ast.expr) -> list[ast.expr]:
    """Flatten unpacking targets so private bindings can be removed independently."""
    match target:
        case ast.Tuple(elts=elements) | ast.List(elts=elements):
            return [
                public_target
                for element in elements
                for public_target in _public_targets(element)
            ]
        case ast.Starred(value=value):
            return _public_targets(value)
        case _:
            return [] if _is_private_target(target) else [target]


@beartype
def _get_selection_lines(
    source: str,
    filename: str,
    selected_text: str | None,
    line_number: int | None,
) -> range | None:
    """Locate selected text using the editor's active line to disambiguate matches."""
    if not selected_text:
        return None

    if line_number is None or line_number < 1:
        raise ValueError(
            f"Cannot locate the selection in {filename!r}: "
            f"expected a positive --line-number, got {line_number!r}."
        )

    selected_text = selected_text.replace("\r\n", "\n")
    occurrences: list[range] = []
    matching: list[range] = []
    offset = 0

    while True:
        start = source.find(selected_text, offset)
        if start == -1:
            break

        end = start + len(selected_text)
        start_line = source.count("\n", 0, start) + 1
        end_line = source.count("\n", 0, end - 1) + 1
        active_end_line = source.count("\n", 0, end) + 1
        lines = range(start_line, end_line + 1)
        occurrences.append(lines)

        if start_line <= line_number <= active_end_line:
            matching.append(lines)

        offset = start + 1

    if not occurrences:
        raise ValueError(
            f"Cannot locate the selection in {filename!r}: selected text "
            f"{selected_text[:80]!r} does not occur in the file. "
            "Save the editor buffer before running the task."
        )

    if not matching:
        locations = ", ".join(
            f"{lines.start}-{lines.stop - 1}" for lines in occurrences[:10]
        )
        raise ValueError(
            f"Cannot locate the selection in {filename!r} at line {line_number}: "
            f"the selected text occurs at line ranges {locations}, "
            "but none touches the editor's active line."
        )

    if 1 < len(matching):
        locations = ", ".join(
            f"{lines.start}-{lines.stop - 1}" for lines in matching[:10]
        )
        raise ValueError(
            f"Ambiguous selection in {filename!r} at line {line_number}: "
            f"{len(matching)} occurrences touch that line "
            f"at line ranges {locations}. Select more surrounding text."
        )

    return matching[0]


@beartype
class _ApiExtractor(ast.NodeTransformer):
    """Retain overlapping public declarations without function implementations."""

    def __init__(self, selection: range | None = None) -> None:
        self.selection = selection

    def visit(self, node: ast.AST) -> ast.AST | None:
        """Filter statements by their original lines, including decorator lines."""
        if self.selection is not None and isinstance(node, ast.stmt):
            start_line = node.lineno
            end_line = node.end_lineno or start_line

            if isinstance(
                node,
                (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef),
            ):
                for decorator in node.decorator_list:
                    start_line = min(start_line, decorator.lineno)

            if not (
                start_line < self.selection.stop and self.selection.start <= end_line
            ):
                return None

        return super().visit(node)

    def _signature_body(
        self, node: ast.FunctionDef | ast.AsyncFunctionDef
    ) -> list[ast.stmt]:
        body: list[ast.stmt] = []

        if node.body:
            first = node.body[0]
            if (
                isinstance(first, ast.Expr)
                and isinstance(first.value, ast.Constant)
                and isinstance(first.value.value, str)
            ):
                body.append(first)

        body.append(ast.Expr(value=ast.Constant(value=Ellipsis)))
        return body

    def generic_visit(self, node: ast.AST) -> ast.AST:
        """Preserve required statement suites when their contents are removed."""
        had_body = bool(getattr(node, "body", None))
        result = super().generic_visit(node)

        if (
            had_body
            and not isinstance(result, ast.Module)
            and not getattr(result, "body", None)
        ):
            result.body = [ast.Expr(value=ast.Constant(value=Ellipsis))]

        return result

    def visit_Import(self, node: ast.Import) -> None:
        return None

    def visit_ImportFrom(self, node: ast.ImportFrom) -> None:
        return None

    def visit_FunctionDef(self, node: ast.FunctionDef) -> ast.FunctionDef | None:
        if _is_private(node.name):
            return None

        node.body = self._signature_body(node)
        return node

    def visit_AsyncFunctionDef(
        self, node: ast.AsyncFunctionDef
    ) -> ast.AsyncFunctionDef | None:
        if _is_private(node.name):
            return None

        node.body = self._signature_body(node)
        return node

    def visit_ClassDef(self, node: ast.ClassDef) -> ast.ClassDef | None:
        if _is_private(node.name):
            return None

        docstring: ast.Expr | None = None
        if node.body:
            first = node.body[0]
            if (
                isinstance(first, ast.Expr)
                and isinstance(first.value, ast.Constant)
                and isinstance(first.value.value, str)
            ):
                docstring = first

        self.generic_visit(node)

        if docstring is not None and not any(
            statement is docstring for statement in node.body
        ):
            node.body.insert(0, docstring)

        return node

    def visit_TypeAlias(self, node: ast.TypeAlias) -> ast.TypeAlias | None:
        if _is_private(node.name.id):
            return None
        else:
            return node

    def visit_Assign(self, node: ast.Assign) -> ast.Assign | None:
        if not any(_is_private_target(target) for target in node.targets):
            return node

        retained_targets: list[ast.expr] = []
        unpacking_changed = False

        for target in node.targets:
            if _is_private_target(target):
                retained_targets.extend(_public_targets(target))
                if isinstance(target, (ast.Tuple, ast.List)):
                    unpacking_changed = True
            else:
                retained_targets.append(target)

        if not retained_targets:
            return None

        node.targets = retained_targets

        # Removing unpacking positions invalidates the original assignment shape.
        if unpacking_changed:
            node.value = ast.Constant(value=Ellipsis)
            node.type_comment = None

        return node

    def visit_AnnAssign(self, node: ast.AnnAssign) -> ast.AnnAssign | None:
        if _is_private_target(node.target):
            return None
        else:
            return node

    def visit_AugAssign(self, node: ast.AugAssign) -> ast.AugAssign | None:
        if _is_private_target(node.target):
            return None
        else:
            return node


@beartype
def extract_api(
    source: str,
    filename: str,
    selection: range | None = None,
) -> str:
    tree = ast.parse(source, filename=filename, type_comments=True)
    result = _ApiExtractor(selection=selection).visit(tree)
    assert isinstance(result, ast.Module)
    ast.fix_missing_locations(result)
    return ast.unparse(result) + "\n"


@beartype
def _main() -> None:
    parser = argparse.ArgumentParser(
        description=(
            "Extract API summaries from Python files, optionally filtering "
            "declarations by the editor selection."
        ),
    )
    parser.add_argument(
        "sources",
        type=Path,
        nargs="+",
        help="Python source files; relative paths use --workspace-folder.",
    )
    parser.add_argument(
        "-o",
        "--output",
        type=Path,
        help="Output Markdown file; defaults to standard output.",
    )
    parser.add_argument(
        "--relative-file",
        type=Path,
        help="Display path for a single source file.",
    )
    parser.add_argument(
        "--workspace-folder",
        type=Path,
        help="Base directory for relative source paths.",
    )
    parser.add_argument(
        "--line-number",
        type=int,
        help="Editor's one-based active line; required for a nonempty selection.",
    )
    parser.add_argument(
        "--extname",
        choices=(".py", ".pyi"),
        help="Editor file extension; otherwise inferred from each source path.",
    )
    parser.add_argument(
        "--selected-text",
        help="Exact editor selection; an empty selection summarizes the full file.",
    )
    arguments = parser.parse_args()

    if len(arguments.sources) != 1:
        if arguments.selected_text or arguments.relative_file is not None:
            parser.error(
                "--selected-text and --relative-file describe one file, "
                f"but received {len(arguments.sources)} source files."
            )

    if arguments.selected_text and (
        arguments.line_number is None or arguments.line_number < 1
    ):
        parser.error(
            "A nonempty --selected-text requires a positive --line-number; "
            f"got {arguments.line_number!r}."
        )

    sections: list[str] = []

    for source in arguments.sources:
        if not source.is_absolute() and arguments.workspace_folder is not None:
            source = arguments.workspace_folder / source

        extension = (
            arguments.extname if arguments.extname is not None else source.suffix
        )
        if extension not in (".py", ".pyi"):
            parser.error(
                f"Cannot summarize {str(source)!r}: extension {extension!r} "
                "is unsupported; expected '.py' or '.pyi'."
            )

        source_text = source.read_text()
        selection = _get_selection_lines(
            source=source_text,
            filename=str(source),
            selected_text=arguments.selected_text,
            line_number=arguments.line_number,
        )
        summary = extract_api(
            source=source_text,
            filename=str(source),
            selection=selection,
        )

        display_path = (
            arguments.relative_file if arguments.relative_file is not None else source
        )
        location = str(display_path)
        if selection is not None:
            location += f":{selection.start}-{selection.stop - 1}"

        fence = "```"
        while fence in summary:
            fence += "`"

        sections.append(f"Summary of `{location}`\n\n{fence}python\n{summary}{fence}\n")

    document = "\n".join(sections)

    if arguments.output is None:
        print(document, end="")
    else:
        arguments.output.write_text(document)

    (plumbum.local["copyq"]["add", "-"] << document).run()
    (plumbum.local["copyq"]["copy", "-"] << document).run()
    plumbum.local["notify-send"]["Summary OK"].run()


if __name__ == "__main__":
    try:
        _main()
    except Exception as error:
        plumbum.local["notify-send"][
            "--expire-time=2000",
            "--urgency=critical",
            "Selection Fail",
            str(error),
        ].run()
        raise
