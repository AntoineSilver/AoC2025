import json
import re
import sys
from html import escape

INLINE_CODE_RE = re.compile(
    r"(?<!`)"
    r"(?P<ticks>`+)"
    r"(?P<code>(?:(?!`)[\s\S])*?)"
    r"(?<!`)(?P=ticks)(?!`)"
    r"\{:(?P<lang>[a-zA-Z0-9_+#.-]+)\}"
)

FENCE_RE = re.compile(r"^ {0,3}(`{3,}|~{3,})")


def transform_line(line: str) -> str:
    def replace(match):
        lang = match.group("lang")
        code = escape(match.group("code"), quote=False)

        # Additionally escape md blocks:
        code = code.replace("*", "\\*")
        code = code.replace("$", "\\$")
        code = code.replace("_", "\\_")

        return f'<code class="inline language-{lang}">' f"{code}" f"</code>"

    return INLINE_CODE_RE.sub(replace, line)


def transform(text: str) -> str:
    lines = text.splitlines(keepends=True)
    result = []

    fence_char = None
    fence_length = 0

    for line in lines:
        stripped = line.rstrip("\r\n")

        # Inside a fenced code block: leave everything untouched.
        if fence_char:
            result.append(line)

            closing = re.match(
                rf"^ {{0,3}}{re.escape(fence_char)}{{{fence_length},}}[ \t]*$",
                stripped,
            )

            if closing:
                fence_char = None
                fence_length = 0

            continue

        # Detect the beginning of a fenced code block.
        fence = FENCE_RE.match(stripped)

        if fence:
            marker = fence.group(1)
            fence_char = marker[0]
            fence_length = len(marker)
            result.append(line)
            continue

        # Don't transform indented code blocks.
        if line.startswith("    ") or line.startswith("\t"):
            result.append(line)
            continue

        result.append(transform_line(line))

    return "".join(result)


def walk(value):
    if isinstance(value, dict):
        # A chapter's Markdown content lives here.
        chapter = value.get("Chapter")

        if isinstance(chapter, dict):
            content = chapter.get("content")

            if isinstance(content, str):
                chapter["content"] = transform(content)

        # Recursively visit nested chapters and other structures.
        for child in value.values():
            walk(child)

    elif isinstance(value, list):
        for child in value:
            walk(child)


if __name__ == "__main__":
    if len(sys.argv) > 1 and sys.argv[1] == "supports":
        sys.exit(0)

    context, book = json.load(sys.stdin)

    walk(book)

    json.dump(book, sys.stdout)
