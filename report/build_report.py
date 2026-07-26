#!/usr/bin/env python3
"""Render report.md as report.html, styled for A4 printing.

A helper, not part of the graded submission. It exists so that report.md stays
the single source of truth: edit the Markdown, re-run this, and print the
resulting HTML to PDF from a browser.

    python3 report/build_report.py

It handles only the Markdown subset the report actually uses -- headings, rules,
paragraphs, fenced code, pipe tables, bullet and numbered lists, block quotes,
and inline code/bold/italic -- which is why it is 150 lines instead of a
dependency.
"""

import html
import os
import re
import sys

CSS = """
@page { size: A4; margin: 14mm 16mm; }

:root {
  --ink: #16181d;
  --muted: #5b6270;
  --rule: #c9cdd6;
  --code-bg: #f4f5f7;
  --code-ink: #1f2937;
}

* { box-sizing: border-box; }

/* Base styles target print. The @page margin supplies all the page padding, so
   body adds none of its own -- doubling them up is what pushes the report onto
   a fifth page. Screen-only framing lives in the @media screen block below. */
body {
  font-family: "DejaVu Serif", Georgia, "Times New Roman", serif;
  font-size: 9.5pt;
  line-height: 1.33;
  color: var(--ink);
  margin: 0;
  padding: 0;
  text-align: justify;
  hyphens: auto;
}

h1 {
  font-size: 14.5pt;
  line-height: 1.25;
  margin: 0 0 1.6mm;
  text-align: left;
}

h2 {
  font-size: 11pt;
  margin: 4.4mm 0 1.6mm;
  padding-bottom: 0.8mm;
  border-bottom: 0.4pt solid var(--rule);
  text-align: left;
  break-after: avoid;
  page-break-after: avoid;
}

p { margin: 0 0 2.1mm; orphans: 2; widows: 2; }

hr {
  border: 0;
  border-top: 0.4pt solid var(--rule);
  margin: 2mm 0 3mm;
}

/* The subtitle block under the title. */
h1 + p { color: var(--muted); text-align: left; }

ul, ol { margin: 0 0 2.2mm; padding-left: 5.5mm; }
li { margin-bottom: 0.9mm; }

code {
  font-family: "DejaVu Sans Mono", "Liberation Mono", Consolas, monospace;
  font-size: 0.86em;
  background: var(--code-bg);
  color: var(--code-ink);
  padding: 0.3mm 0.9mm;
  border-radius: 1.2pt;
  /* pre-wrap, not nowrap: a long span such as a quoted error message can then
     break at its spaces instead of forcing a short line and stretched
     justification, while identifiers (having no spaces) still never split. */
  white-space: pre-wrap;
}

pre {
  font-family: "DejaVu Sans Mono", "Liberation Mono", Consolas, monospace;
  font-size: 7.5pt;
  line-height: 1.28;
  background: var(--code-bg);
  border-left: 1.6pt solid var(--rule);
  margin: 0 0 2.4mm;
  padding: 1.8mm 2.4mm;
  overflow-x: auto;
  white-space: pre;
  break-inside: avoid;
  page-break-inside: avoid;
}

pre code {
  background: none;
  padding: 0;
  font-size: inherit;
  white-space: pre;
  border-radius: 0;
}

table {
  border-collapse: collapse;
  width: 100%;
  font-size: 8.2pt;
  margin: 0 0 2.4mm;
  text-align: left;
}

thead { display: table-header-group; }
tr { break-inside: avoid; page-break-inside: avoid; }

th, td {
  border-bottom: 0.3pt solid var(--rule);
  padding: 0.7mm 1.4mm;
  text-align: left;
  vertical-align: top;
}

th { border-bottom-width: 0.8pt; font-weight: bold; }

table code { white-space: pre-wrap; background: none; padding: 0; }

blockquote {
  margin: 2.4mm 0;
  padding: 2mm 2.6mm;
  border-left: 1.6pt solid var(--rule);
  background: #fafbfc;
  font-size: 9pt;
  text-align: left;
}

blockquote p:last-child, blockquote ul:last-child { margin-bottom: 0; }

strong { font-weight: bold; }

/* Written as <!-- pagebreak --> in the Markdown. Used to start Parts D and E on
   a fresh page, since the brief caps each of them at one page. */
.page-break { height: 0; break-before: page; page-break-before: always; }
/* A heading that starts a fresh page needs no leading gap -- the @page margin
   already provides it, and reclaiming this buys a few lines on a tight page. */
.page-break + h2 { margin-top: 0; }
@media screen { .page-break { border-top: 1pt dashed var(--rule); margin: 6mm 0; } }

/* On screen only, frame the text as a page. None of this reaches the PDF. */
@media screen {
  body {
    max-width: 176mm;
    margin: 8mm auto;
    padding: 12mm 10mm 16mm;
    background: #fff;
    box-shadow: 0 0 0 1px #e6e8ec;
  }
}
"""


def esc(text):
    return html.escape(text, quote=False)


def inline(text):
    """Inline markup: `code`, **bold**, *italic*.

    Code spans are lifted out into placeholders before the emphasis passes run,
    rather than being handled by splitting the string. Splitting would put the
    opening and closing `**` of a phrase like `**the `Expr` type**` into
    different pieces, so the emphasis would never be matched -- and it also
    protects any `*` inside a code span from being read as emphasis.
    """
    spans = []

    def stash(match):
        spans.append(match.group(1))
        return "\x00%d\x00" % (len(spans) - 1)

    out = esc(re.sub(r"`([^`]+)`", stash, text))
    out = re.sub(r"\*\*(.+?)\*\*", r"<strong>\1</strong>", out)
    out = re.sub(r"(?<!\*)\*([^*]+)\*(?!\*)", r"<em>\1</em>", out)
    return re.sub(
        r"\x00(\d+)\x00",
        lambda match: "<code>" + esc(spans[int(match.group(1))]) + "</code>",
        out,
    )


def render_table(rows):
    """rows[0] is the header, rows[1] the alignment separator (ignored)."""

    def cells(line):
        return [c.strip() for c in line.strip().strip("|").split("|")]

    body = ["<table>", "<thead><tr>"]
    body += ["<th>" + inline(c) + "</th>" for c in cells(rows[0])]
    body.append("</tr></thead>")
    body.append("<tbody>")
    for line in rows[2:]:
        body.append("<tr>" + "".join("<td>" + inline(c) + "</td>" for c in cells(line)) + "</tr>")
    body += ["</tbody>", "</table>"]
    return "\n".join(body)


def convert(md):
    """Convert the Markdown subset used by report.md into HTML."""
    lines = md.split("\n")
    out = []
    para = []
    index = 0

    def flush_para():
        if para:
            out.append("<p>" + inline(" ".join(para)) + "</p>")
            para.clear()

    while index < len(lines):
        line = lines[index]
        stripped = line.strip()

        if stripped == "<!-- pagebreak -->":
            flush_para()
            out.append('<div class="page-break"></div>')
            index += 1
            continue

        # Fenced code block: emitted verbatim, no inline markup.
        if stripped.startswith("```"):
            flush_para()
            index += 1
            block = []
            while index < len(lines) and not lines[index].strip().startswith("```"):
                block.append(lines[index])
                index += 1
            index += 1
            out.append("<pre><code>" + esc("\n".join(block)) + "</code></pre>")
            continue

        # Pipe table.
        if stripped.startswith("|"):
            flush_para()
            rows = []
            while index < len(lines) and lines[index].strip().startswith("|"):
                rows.append(lines[index])
                index += 1
            out.append(render_table(rows))
            continue

        # Block quote: strip the markers and convert the contents recursively.
        if stripped.startswith(">"):
            flush_para()
            block = []
            while index < len(lines) and lines[index].strip().startswith(">"):
                block.append(re.sub(r"^\s*>\s?", "", lines[index]))
                index += 1
            out.append("<blockquote>" + convert("\n".join(block)) + "</blockquote>")
            continue

        # Bullet or numbered list. Continuation lines are indented, so they are
        # folded into the item they belong to.
        bullet = re.match(r"^(\s*)([-*]|\d+\.)\s+(.*)$", line)
        if bullet:
            flush_para()
            tag = "ul" if bullet.group(2) in ("-", "*") else "ol"
            # A later marker only starts a new item if it sits at the same
            # indent as the first one. Without that test, a wrapped line
            # beginning with something like "2016." reads as a list marker and
            # silently splits the item in two.
            base_indent = len(bullet.group(1))
            items = []
            while index < len(lines):
                match = re.match(r"^(\s*)([-*]|\d+\.)\s+(.*)$", lines[index])
                if match and len(match.group(1)) == base_indent:
                    items.append(match.group(3).strip())
                    index += 1
                elif lines[index].startswith((" ", "\t")) and lines[index].strip() and items:
                    items[-1] += " " + lines[index].strip()
                    index += 1
                else:
                    break
            out.append("<" + tag + ">")
            out += ["<li>" + inline(item) + "</li>" for item in items]
            out.append("</" + tag + ">")
            continue

        if re.fullmatch(r"-{3,}|\*{3,}|_{3,}", stripped):
            flush_para()
            out.append("<hr>")
            index += 1
            continue

        heading = re.match(r"^(#{1,4})\s+(.*)$", stripped)
        if heading:
            flush_para()
            level = len(heading.group(1))
            out.append(f"<h{level}>{inline(heading.group(2))}</h{level}>")
            index += 1
            continue

        if not stripped:
            flush_para()
            index += 1
            continue

        para.append(stripped)
        index += 1

    flush_para()
    return "\n".join(out)


def main():
    here = os.path.dirname(os.path.abspath(__file__))
    source = os.path.join(here, "report.md")
    target = os.path.join(here, "report.html")

    with open(source, encoding="utf-8") as handle:
        md = handle.read()

    title_match = re.search(r"^#\s+(.*)$", md, re.M)
    title = title_match.group(1) if title_match else "Report"

    page = (
        "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n"
        '<meta charset="utf-8">\n'
        '<meta name="viewport" content="width=device-width, initial-scale=1">\n'
        f"<title>{esc(title)}</title>\n"
        f"<style>{CSS}</style>\n"
        "</head>\n<body>\n" + convert(md) + "\n</body>\n</html>\n"
    )

    with open(target, "w", encoding="utf-8") as handle:
        handle.write(page)

    print(f"wrote {target} ({len(page):,} bytes)")
    print("To produce the PDF: open it in a browser and use Print -> Save as PDF.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
