#!/usr/bin/env python3
"""Drives `<compiler> lsp` over stdio the way an editor does.

Spawns the language server, speaks JSON-RPC with Content-Length framing, and
checks the lifecycle (initialize, shutdown, exit and its exit code), the error
responses, the diagnostics published for an open buffer (a type error
reported at the right UTF-16 range, then cleared once the buffer is fixed or
closed), the hovers answered for it, go-to-definition, find-references,
rename and the document outline over a two-file project, and completion in each
context the host completes, also while the buffer does not parse, the
formatting edits and quick fixes it offers, the inlay hints it shows, the
semantic tokens of a buffer and the unknown-key warnings of `ignis.toml`.
The erroneous text only ever exists in the editor buffer, so the diagnostic
also proves analysis reads open documents instead of the disk.

The compiler comes from `--compiler PATH` or `$IGNIS_LSP_COMPILER`. Without
one, or when the path is not an executable file, every test is skipped. The
standard library root comes from `$IGNIS_STD_PATH`, defaulting to this
repository's `std/`. The host compiler (`ignis lsp`) answers the same script,
which makes it usable as a reference.

Usage:
  IGNIS_LSP_COMPILER=build/bootstrap/stage2/ignis python3 scripts/tests/test_selfhost_lsp.py
  python3 scripts/tests/test_selfhost_lsp.py --compiler build/bootstrap/stage1/ignis -v
"""

import json
import os
import queue
import shutil
import subprocess
import sys
import tempfile
import threading
import unittest
from pathlib import Path
from urllib.parse import unquote, urlparse

REPOSITORY_ROOT = Path(__file__).resolve().parent.parent.parent
MESSAGE_TIMEOUT_SECONDS = 120
MAX_MESSAGE_BYTES = 64 * 1024 * 1024

# The type error sits after a string holding a two-unit emoji and a two-byte
# letter on the same line, so its UTF-16 column (31) differs from its byte
# column (34). The host spans this error the same way, so the script also
# holds against `ignis lsp`.
BROKEN_SOURCE = (
  "function measure(label: str): i32 {\n"
  "  return 3;\n"
  "}\n"
  "\n"
  "function main(): i32 {\n"
  '  let label: str = "héllo 😀"; let count: i32 = label;\n'
  "  return count;\n"
  "}\n"
)
FIXED_SOURCE = BROKEN_SOURCE.replace("let count: i32 = label;", "let count: i32 = measure(label);")
EXPECTED_RANGE = {"start": {"line": 5, "character": 31}, "end": {"line": 5, "character": 54}}
EXPECTED_CODE = "A0045"
EXPECTED_MESSAGE = "Type mismatch: expected 'i32', found 'str'"

# A project file whose `[package]` table misspells `name` on line 3.
UNKNOWN_KEY_PROJECT = (
  "[package]\n"
  'name = "lsp-test"\n'
  'version = "0.1.0"\n'
  'nmae = "typo"\n'
  "\n"
  "[build]\n"
  'source_dir = "src"\n'
  'entry = "main.ign"\n'
)

# The hover sources: `main.ign` uses a record, a documented function and a
# function imported from `util.ign`. `count` is declared after a string with
# a two-unit emoji and a two-byte letter, so its UTF-16 column differs from
# its byte column.
HOVER_UTIL_SOURCE = (
  "/// Doubles a value.\n"
  "export function double(value: i32): i32 {\n"
  "  return value * 2;\n"
  "}\n"
)
HOVER_SOURCE = (
  'import double from "./util";\n'
  "\n"
  "record Point {\n"
  "  /// Horizontal.\n"
  "  public x: i32;\n"
  "  public y: i32;\n"
  "}\n"
  "\n"
  "/// Adds two numbers.\n"
  "function add(left: i32, right: i32): i32 {\n"
  "  return left + right;\n"
  "}\n"
  "\n"
  "function main(): i32 {\n"
  '  let label: str = "héllo 😀"; let count: i32 = add(1, 2);\n'
  "  let point: Point = Point { x: count, y: 2 };\n"
  "\n"
  "  return point.x + double(count);\n"
  "}\n"
)
HOVER_COUNT = "main\n\n```ignis\nlet count: i32\n```\n\n*Defined in `main.ign`*"
HOVER_ADD = (
  "main\n\n```ignis\nfunction add(left: i32, right: i32): i32\n```\n\n---\n\n"
  "Adds two numbers.\n\n*Defined in `main.ign`*"
)
HOVER_FIELD = (
  "main\n\n```ignis\nx: i32\n```\n\n(field of `Point`)\n\n---\n\n"
  "Horizontal.\n\n*Defined in `main.ign`*"
)
HOVER_DOUBLE = (
  "util\n\n```ignis\nfunction double(value: i32): i32\n```\n\n---\n\n"
  "Doubles a value.\n\n*Defined in `util.ign`*"
)


# The navigation sources: `main.ign` declares a constant after a string with
# a two-unit emoji and a two-byte letter on the same line, a namespace, a
# record with fields and methods and an enum, and calls a function of
# `util.ign`, one of the standard library, a method and a field.
NAVIGATION_UTIL_SOURCE = HOVER_UTIL_SOURCE
NAVIGATION_SOURCE = (
  'import double from "./util";\n'
  'import Io from "std::io";\n'
  "\n"
  'const GREETING: str = "héllo 😀"; const SCALE: i32 = 3;\n'
  "\n"
  "namespace Shapes {\n"
  "  const LIMIT: i32 = 4;\n"
  "\n"
  "  function area(side: i32): i32 {\n"
  "    return side * side;\n"
  "  }\n"
  "}\n"
  "\n"
  "record Point {\n"
  "  public x: i32;\n"
  "  public y: i32;\n"
  "\n"
  "  public length(&self): i32 {\n"
  "    return self.x + self.y;\n"
  "  }\n"
  "\n"
  "  public static origin(): Point {\n"
  "    return Point { x: 0, y: 0 };\n"
  "  }\n"
  "}\n"
  "\n"
  "enum Mode {\n"
  "  FAST,\n"
  "  SLOW,\n"
  "}\n"
  "\n"
  "function main(): i32 {\n"
  '  let label: str = "héllo 😀"; let count: i32 = double(SCALE);\n'
  "  let point: Point = Point::origin();\n"
  "  Io::println(label);\n"
  "\n"
  "  return point.x + point.length() + double(count) + Shapes::area(Shapes::LIMIT);\n"
  "}\n"
)

# The outline of `NAVIGATION_SOURCE`: (name, SymbolKind, children).
NAVIGATION_OUTLINE = [
  ("GREETING", 14, []),
  ("SCALE", 14, []),
  ("Shapes", 3, [("LIMIT", 14, []), ("area", 12, [])]),
  ("Point", 23, [("x", 8, []), ("y", 8, []), ("length", 6, []), ("origin", 6, [])]),
  ("Mode", 10, [("FAST", 22, []), ("SLOW", 22, [])]),
  ("main", 12, []),
]


# Formatting sources. The unformatted one ends without a line break after a
# string holding a two-unit emoji and a two-byte letter, so the end of the
# whole-document edit has a UTF-16 column (44) that differs from its byte
# column.
UNFORMATTED_SOURCE = 'function main(): str {  return "héllo 😀"; }'
FORMATTED_SOURCE = 'function main(): str {\n  return "héllo 😀";\n}\n'
UNPARSABLE_SOURCE = "function main(: void {\n"
FORMATTING_OPTIONS = {"tabSize": 8, "insertSpaces": False}

# An unused import on the line after a comment with non-ASCII text.
CODE_ACTION_SOURCE = (
  "// héllo 😀\n"
  'import double from "./util";\n'
  "\n"
  "function main(): i32 {\n"
  "  return 0;\n"
  "}\n"
)

# The semantic-token source: every token class, a string and a character
# with non-ASCII text, a comment and a template literal over two lines, and
# a signed number, which the host lexes as one token.
SEMANTIC_SOURCE = (
  'import double from "./util";\n'
  'import Io from "std::io";\n'
  "\n"
  "/* A comment over\n"
  "   two lines, héllo 😀 */\n"
  "/// The origin.\n"
  "@packed\n"
  "record Point {\n"
  "  public x: i32;\n"
  "\n"
  "  public static origin(): Point {\n"
  "    return Point { x: 0 };\n"
  "  }\n"
  "}\n"
  "\n"
  "enum Mode {\n"
  "  FAST,\n"
  "  SLOW,\n"
  "}\n"
  "\n"
  "namespace Shapes {\n"
  "  const LIMIT: i32 = 4;\n"
  "}\n"
  "\n"
  "function twice(value: i32): i32 {\n"
  "  return value * 2;\n"
  "}\n"
  "\n"
  "function main(): i32 {\n"
  "  let mut total: i32 = @sizeOf<i64>() as i32;\n"
  '  let text: str = "héllo 😀";\n'
  "  let banner = `two\n"
  "lines`;\n"
  "  let letter: char = 'é';\n"
  "  total += -1 + 0x1F;\n"
  "  Io::println(text);\n"
  "  let mode: Mode = Mode::FAST;\n"
  "  return total + Point::origin().x + double(Shapes::LIMIT) + twice(2);\n"
  "}\n"
)
# A local named with non-ASCII letters: five UTF-16 units, seven bytes.
SEMANTIC_UNICODE_SOURCE = "function main(): i32 {\n  let größe: i32 = 1;\n  return größe;\n}\n"
# Every kind of inlay hint: the inferred types of `label`, `total` and `mode`,
# the parameter names of `add(1, 2)` and the scrutinee's type after
# `match (total`. A string holding a two-unit emoji and a two-byte letter
# sits before `total` and the arguments on the same line, so their UTF-16
# columns differ from their byte columns.
INLAY_SOURCE = (
  "function add(left: i32, right: i32): i32 {\n"
  "  return left + right;\n"
  "}\n"
  "\n"
  "function main(): i32 {\n"
  '  let label = "héllo 😀"; let total = add(1, 2);\n'
  "  let mode = match (total) { 3 -> 1, _ -> 0, };\n"
  "  return mode;\n"
  "}\n"
)
WHOLE_DOCUMENT = {"start": {"line": 0, "character": 0}, "end": {"line": 100, "character": 0}}


def inlay_hints_of(text):
  """The inlay hints expected for `INLAY_SOURCE`, placed in `text`, in
  position order."""
  return [
    {"position": position_of(text, "label", delta=5), "label": ": str", "kind": 1},
    {"position": position_of(text, "total", delta=5), "label": ": i32", "kind": 1},
    {"position": position_of(text, "add(1", delta=4), "label": "left: ", "kind": 2},
    {"position": position_of(text, "add(1, 2", delta=7), "label": "right: ", "kind": 2},
    {"position": position_of(text, "mode", delta=4), "label": ": i32", "kind": 1},
    {"position": position_of(text, "match (total", delta=12), "label": ": i32", "kind": 1, "paddingLeft": True},
  ]


def in_position_order(hints):
  return sorted(hints, key=lambda hint: (hint["position"]["line"], hint["position"]["character"], hint["label"]))


def position_of(text, needle, occurrence=1, delta=0):
  """The LSP position `delta` characters into the `occurrence`th `needle`."""
  offset = -1

  for _ in range(occurrence):
    offset = text.index(needle, offset + 1)

  offset += delta
  line_start = text.rfind("\n", 0, offset) + 1
  column = len(text[line_start:offset].encode("utf-16-le")) // 2
  return {"line": text.count("\n", 0, offset), "character": column}


def range_of(text, needle, occurrence=1, delta=0, length=None):
  """The LSP range of `length` characters (all of `needle` by default) from
  `delta` characters into the `occurrence`th `needle`."""
  if length is None:
    length = len(needle) - delta

  return {
    "start": position_of(text, needle, occurrence, delta),
    "end": position_of(text, needle, occurrence, delta + length),
  }


def span_of(text, first, last):
  """The LSP range from the first `first` to the end of the first `last`
  after it."""
  start = text.index(first)
  end = text.index(last, start) + len(last)
  return range_of(text[:end], first, length=end - start)


def text_in(text, lsp_range):
  """The characters of `text` an LSP range covers."""
  lines = text.split("\n")

  def offset(position):
    line = lines[position["line"]]
    units = 0
    column = 0

    while units < position["character"] and column < len(line):
      units += len(line[column].encode("utf-16-le")) // 2
      column += 1

    return sum(len(previous) + 1 for previous in lines[:position["line"]]) + column

  return text[offset(lsp_range["start"]):offset(lsp_range["end"])]


def outline_of(symbols):
  """The (name, kind, children) tree of a DocumentSymbol list."""
  return [(symbol["name"], symbol["kind"], outline_of(symbol.get("children", []))) for symbol in symbols]


def take_compiler_argument(argv):
  """Removes `--compiler PATH` from argv and returns PATH, or None."""
  if "--compiler" not in argv:
    return None

  index = argv.index("--compiler")

  if index + 1 >= len(argv):
    raise SystemExit("--compiler needs a path")

  path = argv[index + 1]
  del argv[index:index + 2]
  return path


COMPILER = take_compiler_argument(sys.argv) or os.environ.get("IGNIS_LSP_COMPILER")


def compiler_path():
  if not COMPILER:
    return None

  path = Path(COMPILER)

  if not path.is_file() or not os.access(path, os.X_OK):
    return None

  return path.resolve()


def frame(body):
  return b"Content-Length: " + str(len(body)).encode("ascii") + b"\r\n\r\n" + body


def read_frame(stream):
  """Reads one framed body from a binary stream, or None at end of input."""
  length = None

  while True:
    line = stream.readline()

    if not line:
      return None

    line = line.rstrip(b"\r\n")

    if not line:
      break

    name, _, value = line.partition(b":")

    if name.strip().lower() == b"content-length":
      length = int(value.strip())

  if length is None:
    raise AssertionError("a message arrived without Content-Length")

  body = stream.read(length)

  if len(body) != length:
    return None

  return body


class LanguageServer:
  """One `lsp` process and a thread that collects what it writes."""

  def __init__(self, compiler, workspace, std_path=None):
    environment = dict(os.environ)
    environment.setdefault("IGNIS_STD_PATH", str(REPOSITORY_ROOT / "std"))

    if std_path is not None:
      environment["IGNIS_STD_PATH"] = str(std_path)

    self.stderr = tempfile.TemporaryFile()
    self.process = subprocess.Popen(
      [str(compiler), "lsp"],
      stdin=subprocess.PIPE,
      stdout=subprocess.PIPE,
      stderr=self.stderr,
      cwd=workspace,
      env=environment,
    )
    self.messages = queue.Queue()
    self.write_lock = threading.Lock()
    self.reader = threading.Thread(target=self.collect, daemon=True)
    self.reader.start()

  def collect(self):
    while True:
      body = read_frame(self.process.stdout)

      if body is None:
        self.messages.put(None)
        return

      message = json.loads(body.decode("utf-8"))

      # The host server registers file watchers with a request of its own.
      if "method" in message and "id" in message:
        self.send({"jsonrpc": "2.0", "id": message["id"], "result": None})
        continue

      self.messages.put(message)

  def send_raw(self, body):
    with self.write_lock:
      self.process.stdin.write(frame(body))
      self.process.stdin.flush()

  def send(self, message):
    self.send_raw(json.dumps(message, ensure_ascii=False).encode("utf-8"))

  def request(self, request_id, method, params=None):
    message = {"jsonrpc": "2.0", "id": request_id, "method": method}

    if params is not None:
      message["params"] = params

    self.send(message)

  def notify(self, method, params=None):
    message = {"jsonrpc": "2.0", "method": method}

    if params is not None:
      message["params"] = params

    self.send(message)

  def next_message(self, accept):
    """The next message `accept` returns true for. Others are dropped."""
    while True:
      try:
        message = self.messages.get(timeout=MESSAGE_TIMEOUT_SECONDS)
      except queue.Empty:
        raise AssertionError("the server sent nothing for %d seconds; stderr:\n%s" % (
          MESSAGE_TIMEOUT_SECONDS, self.stderr_text()))

      if message is None:
        raise AssertionError("the server closed its output; stderr:\n%s" % self.stderr_text())

      if accept(message):
        return message

  def response(self, request_id):
    return self.next_message(lambda message: "method" not in message and message.get("id") == request_id)

  def published(self, uri):
    return self.next_message(
      lambda message: message.get("method") == "textDocument/publishDiagnostics"
      and message["params"]["uri"] == uri
    )["params"]

  def initialize(self, workspace):
    self.request(1, "initialize", {
      "processId": os.getpid(),
      "rootUri": Path(workspace).as_uri(),
      "capabilities": {},
    })
    result = self.response(1)["result"]
    self.notify("initialized", {})
    return result

  def hover(self, request_id, uri, position):
    self.request(request_id, "textDocument/hover", {"textDocument": {"uri": uri}, "position": position})
    return self.response(request_id)["result"]

  def definition(self, request_id, uri, position):
    self.request(request_id, "textDocument/definition", {"textDocument": {"uri": uri}, "position": position})
    return self.response(request_id)["result"]

  def references(self, request_id, uri, position, include_declaration):
    self.request(request_id, "textDocument/references", {
      "textDocument": {"uri": uri},
      "position": position,
      "context": {"includeDeclaration": include_declaration},
    })
    return self.response(request_id)["result"]

  def rename(self, request_id, uri, position, new_name):
    self.request(request_id, "textDocument/rename", {
      "textDocument": {"uri": uri},
      "position": position,
      "newName": new_name,
    })
    return self.response(request_id)["result"]

  def completion(self, request_id, uri, position):
    self.request(request_id, "textDocument/completion", {"textDocument": {"uri": uri}, "position": position})
    return self.response(request_id)["result"]

  def document_symbols(self, request_id, uri):
    self.request(request_id, "textDocument/documentSymbol", {"textDocument": {"uri": uri}})
    return self.response(request_id)["result"]

  def formatting(self, request_id, uri):
    self.request(request_id, "textDocument/formatting", {"textDocument": {"uri": uri}, "options": FORMATTING_OPTIONS})
    return self.response(request_id)["result"]

  def semantic_tokens(self, request_id, uri):
    self.request(request_id, "textDocument/semanticTokens/full", {"textDocument": {"uri": uri}})
    return self.response(request_id)["result"]

  def code_actions(self, request_id, uri, diagnostics):
    self.request(request_id, "textDocument/codeAction", {
      "textDocument": {"uri": uri},
      "range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
      "context": {"diagnostics": diagnostics},
    })
    return self.response(request_id)["result"]

  def inlay_hints(self, request_id, uri, lsp_range):
    self.request(request_id, "textDocument/inlayHint", {"textDocument": {"uri": uri}, "range": lsp_range})
    return self.response(request_id)["result"]

  def wait(self):
    self.process.stdin.close()

    try:
      return self.process.wait(timeout=MESSAGE_TIMEOUT_SECONDS)
    except subprocess.TimeoutExpired:
      self.process.kill()
      raise AssertionError("the server did not exit")

  def stderr_text(self):
    self.stderr.seek(0)
    return self.stderr.read().decode("utf-8", "replace")

  def close(self):
    if self.process.poll() is None:
      self.process.kill()
      self.process.wait()

    self.process.stdout.close()
    self.stderr.close()


@unittest.skipIf(compiler_path() is None, "no compiler: pass --compiler PATH or set IGNIS_LSP_COMPILER")
class LanguageServerTest(unittest.TestCase):

  def setUp(self):
    self.workspace = tempfile.mkdtemp(prefix="ignis-lsp-test-")
    self.addCleanup(shutil.rmtree, self.workspace, True)
    self.server = LanguageServer(compiler_path(), self.workspace)
    self.addCleanup(self.server.close)

  def source_file(self, name, text):
    path = Path(self.workspace) / name
    path.write_text(text, encoding="utf-8")
    return path.resolve().as_uri()

  def test_diagnostics_follow_the_buffer_and_the_session_ends_cleanly(self):
    uri = self.source_file("main.ign", FIXED_SOURCE)

    capabilities = self.server.initialize(self.workspace)["capabilities"]
    self.assertEqual(capabilities["textDocumentSync"], 1)

    self.server.notify("textDocument/didOpen", {
      "textDocument": {"uri": uri, "languageId": "ignis", "version": 1, "text": BROKEN_SOURCE},
    })
    opened = self.server.published(uri)

    if "-v" in sys.argv:
      print("\npublished after didOpen: " + json.dumps(opened, ensure_ascii=False), file=sys.stderr)

    self.assertEqual(len(opened["diagnostics"]), 1, opened)
    diagnostic = opened["diagnostics"][0]
    self.assertEqual(diagnostic["range"], EXPECTED_RANGE)
    self.assertEqual(diagnostic["severity"], 1)
    self.assertEqual(diagnostic["code"], EXPECTED_CODE)
    self.assertEqual(diagnostic["source"], "ignis")
    self.assertEqual(diagnostic["message"], EXPECTED_MESSAGE)

    self.server.notify("textDocument/didChange", {
      "textDocument": {"uri": uri, "version": 2},
      "contentChanges": [{"text": FIXED_SOURCE}],
    })
    changed = self.server.published(uri)

    if "-v" in sys.argv:
      print("published after didChange: " + json.dumps(changed, ensure_ascii=False), file=sys.stderr)

    self.assertEqual(changed["diagnostics"], [])

    self.server.request(2, "shutdown")
    self.assertIsNone(self.server.response(2)["result"])

    self.server.notify("exit")
    self.assertEqual(self.server.wait(), 0)

  def test_use_after_move_is_published_as_the_build_reports_it(self):
    # `ignis build` reports O0001 from the ownership check, a pass that runs
    # after the analyzer; the editor shows it at the same range.
    source = (
      "function consume(text: String): void {\n"
      "  let kept: String = text;\n"
      "  kept.length();\n"
      "}\n"
      "\n"
      "function main(): i32 {\n"
      "  let values: String = String::create(\"abc\");\n"
      "  consume(values);\n"
      "  return values.length() as i32;\n"
      "}\n"
    )
    uri = self.source_file("main.ign", source)
    self.server.initialize(self.workspace)
    self.open_buffer(uri, source)
    published = self.server.published(uri)
    self.show("published for use after move", published)

    self.assertEqual(len(published["diagnostics"]), 1, published)
    diagnostic = published["diagnostics"][0]
    self.assertEqual(diagnostic["code"], "O0001")
    self.assertEqual(diagnostic["severity"], 1)
    self.assertEqual(diagnostic["source"], "ignis")
    self.assertEqual(diagnostic["message"], "Use of moved value 'values'")
    self.assertEqual(diagnostic["range"], {"start": {"line": 8, "character": 9}, "end": {"line": 8, "character": 15}})

    fixed = source.replace("consume(values);", "consume(values.clone());")
    self.server.notify("textDocument/didChange", {
      "textDocument": {"uri": uri, "version": 2},
      "contentChanges": [{"text": fixed}],
    })
    self.assertEqual(self.server.published(uri)["diagnostics"], [])
    self.finish(2)

  def test_closing_a_document_clears_its_diagnostics(self):
    uri = self.source_file("main.ign", FIXED_SOURCE)
    self.server.initialize(self.workspace)

    self.server.notify("textDocument/didOpen", {
      "textDocument": {"uri": uri, "languageId": "ignis", "version": 1, "text": BROKEN_SOURCE},
    })
    opened = self.server.published(uri)
    self.assertEqual(len(opened["diagnostics"]), 1, opened)

    # The host clears a closed file's diagnostics too:
    # crates/ignis_lsp/src/server.rs, `did_close`.
    self.server.notify("textDocument/didClose", {"textDocument": {"uri": uri}})
    closed = self.server.published(uri)
    self.assertEqual(closed["diagnostics"], [])
    self.assertNotIn("version", closed)

    self.server.request(2, "shutdown")
    self.assertIsNone(self.server.response(2)["result"])

    self.server.notify("exit")
    self.assertEqual(self.server.wait(), 0)

  def assert_hover(self, request_id, uri, text, needle, expected, occurrence=1, delta=0):
    result = self.server.hover(request_id, uri, position_of(text, needle, occurrence, delta))

    if "-v" in sys.argv:
      print("hover %r: %s" % (needle, json.dumps(result, ensure_ascii=False)), file=sys.stderr)

    self.assertIsNotNone(result, needle)
    self.assertEqual(result["contents"], {"kind": "markdown", "value": expected})
    return result

  def test_hovers_describe_what_is_under_the_cursor(self):
    self.source_file("util.ign", HOVER_UTIL_SOURCE)
    uri = self.source_file("main.ign", HOVER_SOURCE)

    capabilities = self.server.initialize(self.workspace)["capabilities"]
    self.assertTrue(capabilities["hoverProvider"])

    self.server.notify("textDocument/didOpen", {
      "textDocument": {"uri": uri, "languageId": "ignis", "version": 1, "text": HOVER_SOURCE},
    })

    declared = self.assert_hover(2, uri, HOVER_SOURCE, "count", HOVER_COUNT, delta=1)
    self.assertEqual(declared["range"], {
      "start": position_of(HOVER_SOURCE, "count"),
      "end": position_of(HOVER_SOURCE, "count", delta=5),
    })
    self.assertNotEqual(declared["range"]["start"]["character"], HOVER_SOURCE.split("\n")[14].index("count"))

    self.assert_hover(3, uri, HOVER_SOURCE, "count", HOVER_COUNT, occurrence=2)
    self.assert_hover(4, uri, HOVER_SOURCE, "add(1", HOVER_ADD)
    self.assert_hover(5, uri, HOVER_SOURCE, "point.x", HOVER_FIELD, delta=6)
    self.assert_hover(6, uri, HOVER_SOURCE, "double(count)", HOVER_DOUBLE, delta=2)

    self.assertIsNone(self.server.hover(7, uri, {"line": 16, "character": 0}))
    self.assertIsNone(self.server.hover(8, uri, position_of(HOVER_SOURCE, "  return point", delta=1)))

    self.server.request(9, "shutdown")
    self.assertIsNone(self.server.response(9)["result"])

    self.server.notify("exit")
    self.assertEqual(self.server.wait(), 0)

  def test_hovers_survive_an_edit_that_breaks_parsing(self):
    self.source_file("util.ign", HOVER_UTIL_SOURCE)
    uri = self.source_file("main.ign", HOVER_SOURCE)
    self.server.initialize(self.workspace)

    self.server.notify("textDocument/didOpen", {
      "textDocument": {"uri": uri, "languageId": "ignis", "version": 1, "text": HOVER_SOURCE},
    })
    self.assert_hover(2, uri, HOVER_SOURCE, "add(1", HOVER_ADD)

    broken = HOVER_SOURCE + "function broken(\n"
    self.server.notify("textDocument/didChange", {
      "textDocument": {"uri": uri, "version": 2},
      "contentChanges": [{"text": broken}],
    })
    self.assert_hover(3, uri, broken, "add(1", HOVER_ADD)

    self.server.request(4, "shutdown")
    self.assertIsNone(self.server.response(4)["result"])

    self.server.notify("exit")
    self.assertEqual(self.server.wait(), 0)

  def test_hovers_after_an_edit_before_them_move_with_the_text(self):
    self.source_file("util.ign", HOVER_UTIL_SOURCE)
    uri = self.source_file("main.ign", HOVER_SOURCE)
    self.server.initialize(self.workspace)

    self.server.notify("textDocument/didOpen", {
      "textDocument": {"uri": uri, "languageId": "ignis", "version": 1, "text": HOVER_SOURCE},
    })
    self.assert_hover(2, uri, HOVER_SOURCE, "add(1", HOVER_ADD)

    broken = "function broken(\n" + HOVER_SOURCE
    self.server.notify("textDocument/didChange", {
      "textDocument": {"uri": uri, "version": 2},
      "contentChanges": [{"text": broken}],
    })
    moved = self.assert_hover(3, uri, broken, "add(1", HOVER_ADD, delta=1)
    self.assertEqual(moved["range"], {
      "start": position_of(broken, "add(1"),
      "end": position_of(broken, "add(1", delta=3),
    })
    self.assertIsNone(self.server.hover(4, uri, position_of(broken, "broken", delta=2)))

    self.server.request(5, "shutdown")
    self.assertIsNone(self.server.response(5)["result"])

    self.server.notify("exit")
    self.assertEqual(self.server.wait(), 0)

  def open_navigation_project(self):
    """Writes the navigation sources, opens `main.ign` and returns the URIs
    of `main.ign` and `util.ign`."""
    util_uri = self.source_file("util.ign", NAVIGATION_UTIL_SOURCE)
    uri = self.source_file("main.ign", NAVIGATION_SOURCE)
    self.server.initialize_result = self.server.initialize(self.workspace)
    capabilities = self.server.initialize_result["capabilities"]
    self.assertTrue(capabilities["definitionProvider"])
    self.assertTrue(capabilities["referencesProvider"])
    self.assertIn("documentSymbolProvider", capabilities)

    self.server.notify("textDocument/didOpen", {
      "textDocument": {"uri": uri, "languageId": "ignis", "version": 1, "text": NAVIGATION_SOURCE},
    })
    return uri, util_uri

  def finish(self, request_id):
    self.server.request(request_id, "shutdown")
    self.assertIsNone(self.server.response(request_id)["result"])

    self.server.notify("exit")
    self.assertEqual(self.server.wait(), 0)

  def show(self, label, result):
    if "-v" in sys.argv:
      print("%s: %s" % (label, json.dumps(result, ensure_ascii=False)), file=sys.stderr)

  def test_definitions_lead_to_declarations_in_the_project_and_std(self):
    uri, util_uri = self.open_navigation_project()
    source = NAVIGATION_SOURCE

    local = self.server.definition(2, uri, position_of(source, "count)", delta=1))
    self.show("definition of a local", local)
    self.assertEqual(local, {"uri": uri, "range": span_of(source, "let count", "double(SCALE);")})

    imported = self.server.definition(3, uri, position_of(source, "double(SCALE)", delta=2))
    self.show("definition of an imported function", imported)
    self.assertEqual(imported["uri"], util_uri)
    self.assertIn("double(value: i32): i32", text_in(NAVIGATION_UTIL_SOURCE, imported["range"]))

    method = self.server.definition(4, uri, position_of(source, "point.length", delta=7))
    self.show("definition of a method", method)
    self.assertEqual(method, {"uri": uri, "range": span_of(source, "length(&self)", "self.y;\n  }")})

    field = self.server.definition(5, uri, position_of(source, "point.x", delta=6))
    self.show("definition of a field", field)
    self.assertEqual(field, {"uri": uri, "range": range_of(source, "x: i32;")})

    constant = self.server.definition(6, uri, position_of(source, "SCALE)", delta=1))
    self.show("definition of a constant", constant)
    self.assertEqual(constant, {"uri": uri, "range": range_of(source, "const SCALE: i32 = 3;")})

    standard = self.server.definition(7, uri, position_of(source, "Io::println", delta=6))
    self.show("definition of a std function", standard)
    self.assertIsNotNone(standard)
    self.assertTrue(standard["uri"].endswith("/std/io/mod.ign"), standard["uri"])
    io_source = Path(unquote(urlparse(standard["uri"]).path)).read_text(encoding="utf-8")
    self.assertIn("println(", text_in(io_source, standard["range"]))

    self.assertIsNone(self.server.definition(8, uri, position_of(source, "  let point", delta=1)))
    self.assertIsNone(self.server.definition(9, uri, {"line": 2, "character": 0}))
    self.finish(10)

  def test_references_follow_includeDeclaration_across_files(self):
    uri, util_uri = self.open_navigation_project()
    source = NAVIGATION_SOURCE
    uses = [
      {"uri": uri, "range": range_of(source, "double from", length=6)},
      {"uri": uri, "range": range_of(source, "double(SCALE)", length=6)},
      {"uri": uri, "range": range_of(source, "double(count)", length=6)},
    ]
    declaration = {"uri": util_uri, "range": range_of(NAVIGATION_UTIL_SOURCE, "double(value", length=6)}

    with_declaration = self.server.references(2, uri, position_of(source, "double(count)", delta=3), True)
    self.show("references with the declaration", with_declaration)
    self.assertEqual(with_declaration, uses + [declaration])

    without_declaration = self.server.references(3, uri, position_of(source, "double(count)", delta=3), False)
    self.assertEqual(without_declaration, uses)

    count_uses = [{"uri": uri, "range": range_of(source, "count)", length=5)}]
    count_declaration = {"uri": uri, "range": range_of(source, "count: i32", length=5)}
    self.assertEqual(self.server.references(4, uri, position_of(source, "count)"), True), [count_declaration] + count_uses)
    self.assertEqual(self.server.references(5, uri, position_of(source, "count: i32", delta=2), False), count_uses)

    field = self.server.references(6, uri, position_of(source, "point.x", delta=6), False)
    self.show("references of a field", field)
    self.assertEqual(field, [
      {"uri": uri, "range": range_of(source, "self.x", delta=5)},
      {"uri": uri, "range": range_of(source, "x: 0", length=1)},
      {"uri": uri, "range": range_of(source, "point.x", delta=6)},
    ])

    self.assertIsNone(self.server.references(7, uri, position_of(source, "  return point", delta=1), True))
    self.finish(8)

  def test_document_symbols_nest_members_with_their_kinds(self):
    uri, _ = self.open_navigation_project()
    source = NAVIGATION_SOURCE

    symbols = self.server.document_symbols(2, uri)
    self.show("document symbols", symbols)
    self.assertEqual(outline_of(symbols), NAVIGATION_OUTLINE)

    by_name = {symbol["name"]: symbol for symbol in symbols}
    self.assertEqual(by_name["Point"]["range"], span_of(source, "record Point", "}\n}"))
    self.assertEqual(by_name["Point"]["selectionRange"], range_of(source, "Point {", length=5))
    self.assertEqual(by_name["SCALE"]["range"], range_of(source, "const SCALE: i32 = 3;"))
    self.assertEqual(by_name["SCALE"]["selectionRange"], range_of(source, "SCALE:", length=5))

    fields = {symbol["name"]: symbol for symbol in by_name["Point"]["children"]}
    self.assertEqual(fields["x"]["range"], range_of(source, "x: i32;"))
    self.assertEqual(fields["x"]["selectionRange"], range_of(source, "x: i32;", length=1))
    self.finish(3)

  def test_navigation_after_an_edit_that_breaks_parsing_moves_with_the_text(self):
    uri, util_uri = self.open_navigation_project()
    self.assertEqual(self.server.definition(2, uri, position_of(NAVIGATION_SOURCE, "double(SCALE)"))["uri"], util_uri)

    broken = "function broken(\n" + NAVIGATION_SOURCE
    self.server.notify("textDocument/didChange", {
      "textDocument": {"uri": uri, "version": 2},
      "contentChanges": [{"text": broken}],
    })

    local = self.server.definition(3, uri, position_of(broken, "count)", delta=1))
    self.assertEqual(local, {"uri": uri, "range": span_of(broken, "let count", "double(SCALE);")})

    uses = self.server.references(4, uri, position_of(broken, "count)"), False)
    self.assertEqual(uses, [{"uri": uri, "range": range_of(broken, "count)", length=5)}])

    symbols = self.server.document_symbols(5, uri)
    self.assertEqual(outline_of(symbols), NAVIGATION_OUTLINE)
    self.assertEqual(
      {symbol["name"]: symbol for symbol in symbols}["Point"]["range"],
      span_of(broken, "record Point", "}\n}"),
    )

    self.assertIsNone(self.server.definition(6, uri, position_of(broken, "broken", delta=2)))
    self.finish(7)

  def rename_edits(self, uri, text, new_name, *places):
    """The `WorkspaceEdit` renaming to `new_name` the names at `places`,
    each a `(needle, occurrence, length)` of `text`."""
    return {"changes": {uri: [
      {"range": range_of(text, needle, occurrence, length=length), "newText": new_name}
      for needle, occurrence, length in places
    ]}}

  def test_rename_edits_every_place_of_a_local_or_a_parameter(self):
    uri, _ = self.open_navigation_project()
    source = NAVIGATION_SOURCE
    self.assertIs(self.server.initialize_result["capabilities"]["renameProvider"], True)

    local = self.server.rename(2, uri, position_of(source, "count)", delta=2), "total")
    self.show("rename of a local", local)
    self.assertEqual(local, self.rename_edits(uri, source, "total", ("count: i32", 1, 5), ("count)", 1, 5)))

    parameter = self.server.rename(3, uri, position_of(source, "side: i32"), "edge")
    self.show("rename of a parameter", parameter)
    self.assertEqual(parameter, self.rename_edits(
      uri, source, "edge", ("side: i32", 1, 4), ("side * side", 1, 4), ("side;", 1, 4)))
    self.finish(4)

  def test_rename_rejects_std_symbols_imports_members_and_invalid_names(self):
    uri, _ = self.open_navigation_project()
    source = NAVIGATION_SOURCE

    self.assertIsNone(self.server.rename(2, uri, position_of(source, "Io::println", delta=6), "printLine"))
    self.assertIsNone(self.server.rename(3, uri, position_of(source, "Io from", delta=1), "Output"))
    self.assertIsNone(self.server.rename(4, uri, position_of(source, "double from", delta=1), "twice"))
    self.assertIsNone(self.server.rename(5, uri, position_of(source, "point.x", delta=6), "left"))
    self.assertIsNone(self.server.rename(6, uri, position_of(source, "SCALE)", delta=1), "FACTOR"))
    self.assertIsNone(self.server.rename(7, uri, position_of(source, "count)"), "1count"))
    self.assertIsNone(self.server.rename(8, uri, position_of(source, "count)"), "function"))
    self.assertIsNone(self.server.rename(9, uri, position_of(source, "count)"), "cöunt"))
    self.assertIsNone(self.server.rename(10, uri, position_of(source, "  let point", delta=1), "renamed"))
    self.finish(11)

  def test_rename_after_an_edit_that_breaks_parsing_moves_with_the_text(self):
    uri, _ = self.open_navigation_project()
    self.assertIsNotNone(self.server.rename(2, uri, position_of(NAVIGATION_SOURCE, "count)"), "total"))

    broken = "function broken(\n" + NAVIGATION_SOURCE
    self.change(uri, 2, broken)
    moved = self.server.rename(3, uri, position_of(broken, "count)", delta=2), "total")
    self.show("rename after a parse-breaking edit", moved)
    self.assertEqual(moved, self.rename_edits(uri, broken, "total", ("count: i32", 1, 5), ("count)", 1, 5)))

    split = NAVIGATION_SOURCE.replace("let count: i32", "let coun t: i32", 1)
    self.change(uri, 3, split)
    self.assertIsNone(self.server.rename(4, uri, position_of(split, "count)", delta=2), "total"))
    self.finish(5)

  def open_completion_project(self):
    """Opens the navigation project and completes once in the text as
    written, so the edits that follow find its analysis."""
    uri, util_uri = self.open_navigation_project()
    baseline = self.server.completion(90, uri, position_of(NAVIGATION_SOURCE, "  return point.x"))
    self.assertIsInstance(baseline, list)
    return uri, util_uri

  def change(self, uri, version, text):
    self.server.notify("textDocument/didChange", {
      "textDocument": {"uri": uri, "version": version},
      "contentChanges": [{"text": text}],
    })

  def complete_after(self, request_id, uri, version, inserted, before="  return point.x"):
    """Writes `inserted` before `before` in the navigation source, as an
    edit, and completes right after it."""
    text = NAVIGATION_SOURCE.replace(before, inserted + before, 1)
    self.change(uri, version, text)
    items = self.server.completion(request_id, uri, position_of(text, inserted + before, delta=len(inserted)))
    self.show("completion after %r" % inserted, items)
    self.assertIsInstance(items, list, inserted)
    return items

  def labels(self, items):
    return [item["label"] for item in items]

  def by_label(self, items):
    return {item["label"]: item for item in items}

  def test_completion_lists_members_and_paths_while_the_buffer_does_not_parse(self):
    uri, _ = self.open_completion_project()
    capabilities = self.server.initialize_result["capabilities"]
    self.assertEqual(sorted(capabilities["completionProvider"]["triggerCharacters"]), [".", ":"])

    members = self.complete_after(2, uri, 2, "point.")
    self.assertEqual(self.labels(members), ["x", "y", "length"])
    self.assertEqual(self.by_label(members)["x"]["kind"], 5)
    self.assertEqual(self.by_label(members)["x"]["detail"], "i32")
    self.assertEqual(self.by_label(members)["length"]["kind"], 2)
    self.assertEqual(self.by_label(members)["length"]["insertText"], "length($0)")
    self.assertEqual(self.by_label(members)["length"]["insertTextFormat"], 2)

    typed = self.complete_after(3, uri, 3, "point.le")
    self.assertEqual(self.labels(typed), ["length"])

    self.assertEqual(self.labels(self.complete_after(4, uri, 4, "Point::")), ["origin"])
    self.assertEqual(sorted(self.labels(self.complete_after(5, uri, 5, "Mode::"))), ["FAST", "SLOW"])
    self.assertEqual(sorted(self.labels(self.complete_after(6, uri, 6, "Shapes::"))), ["LIMIT", "area"])
    self.assertIn("println", self.labels(self.complete_after(7, uri, 7, "Io::printl")))
    self.finish(8)

  def test_completion_after_non_ascii_text_on_the_same_line(self):
    uri, _ = self.open_completion_project()
    before = " let count: i32"
    text = NAVIGATION_SOURCE.replace(before, " point." + before, 1)
    self.change(uri, 2, text)

    position = position_of(text, "😀\"; point.", delta=len("😀\"; point."))
    line = text.split("\n")[position["line"]]
    typed = line[:line.index("😀\"; point.") + len("😀\"; point.")]
    self.assertNotEqual(position["character"], len(typed.encode("utf-8")))
    items = self.server.completion(2, uri, position)
    self.show("completion after non-ASCII text", items)
    self.assertEqual(self.labels(items), ["x", "y", "length"])
    self.finish(3)

  def test_completion_lists_identifiers_record_fields_imports_and_at_items(self):
    uri, _ = self.open_completion_project()

    identifiers = self.by_label(self.complete_after(2, uri, 2, "dou"))
    self.assertEqual(identifiers["double"]["kind"], 3)
    self.assertEqual(identifiers["double"]["detail"], "function(value: i32): i32")
    self.assertEqual(identifiers["double"]["insertText"], "double(${1:value})")
    self.assertEqual(identifiers["double"]["insertTextFormat"], 2)

    fields = self.complete_after(3, uri, 3, "let other: Point = Point { x: 1, ")
    self.assertEqual(self.labels(fields), ["y"])
    self.assertEqual(fields[0]["insertText"], "y: $0")

    imports = self.complete_after(4, uri, 4, 'import Vector from "std::vec', before="const GREETING")
    self.assertEqual(self.labels(imports), ["std::vector"])
    self.assertEqual(imports[0]["kind"], 9)
    self.assertEqual(imports[0]["insertText"], "vector")

    at = self.complete_after(5, uri, 5, "@si")
    self.assertEqual(self.labels(at), ["sizeOf"])
    self.assertEqual(at[0]["insertText"], "sizeOf<${1:T}>()")

    keywords = self.by_label(self.complete_after(6, uri, 6, ""))
    for keyword in ("if", "let", "return", "while"):
      self.assertEqual(keywords[keyword]["kind"], 14, keyword)

    self.assertIn("count", keywords)
    self.assertEqual(keywords["count"]["detail"], "(local)")
    self.finish(7)

  def open_buffer(self, uri, text):
    self.server.notify("textDocument/didOpen", {
      "textDocument": {"uri": uri, "languageId": "ignis", "version": 1, "text": text},
    })

  def test_formatting_replaces_the_buffer_with_one_edit(self):
    uri = self.source_file("main.ign", FORMATTED_SOURCE)
    capabilities = self.server.initialize(self.workspace)["capabilities"]
    self.assertTrue(capabilities["documentFormattingProvider"])
    self.assertNotIn("documentRangeFormattingProvider", capabilities)

    self.open_buffer(uri, UNFORMATTED_SOURCE)
    edits = self.server.formatting(2, uri)
    self.show("formatting an unformatted buffer", edits)
    self.assertEqual(edits, [{
      "range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 44}},
      "newText": FORMATTED_SOURCE,
    }])

    self.change(uri, 2, FORMATTED_SOURCE)
    self.assertEqual(self.server.formatting(3, uri), [])

    self.change(uri, 3, UNPARSABLE_SOURCE)
    self.assertEqual(self.server.formatting(4, uri), [])

    self.assertEqual(self.server.formatting(5, Path(self.workspace, "closed.ign").as_uri()), [])
    self.finish(6)

  def test_formatting_follows_the_project_formatter_config(self):
    (Path(self.workspace) / "ignisfmt.toml").write_text("indent_width = 4\n", encoding="utf-8")
    uri = self.source_file("main.ign", FORMATTED_SOURCE)
    self.server.initialize(self.workspace)

    self.open_buffer(uri, UNFORMATTED_SOURCE)
    edits = self.server.formatting(2, uri)
    self.assertEqual([edit["newText"] for edit in edits], [FORMATTED_SOURCE.replace("  return", "    return")])
    self.finish(3)

  def semantic_tokens_at(self, uri, request_id):
    """The semantic tokens of `uri` by (line, character), each as (length,
    type, modifiers). Tokens come sorted and never overlap."""
    result = self.server.semantic_tokens(request_id, uri)
    self.show("semantic tokens", result)
    data = result["data"]
    self.assertEqual(len(data) % 5, 0)

    tokens = {}
    line = 0
    character = 0
    previous_end = None

    for index in range(0, len(data), 5):
      delta_line, delta_start, length, token_type, modifiers = data[index:index + 5]

      if delta_line > 0:
        line += delta_line
        character = delta_start
        previous_end = None
      else:
        character += delta_start

      if previous_end is not None:
        self.assertGreaterEqual(character, previous_end)

      tokens[(line, character)] = (length, token_type, modifiers)
      previous_end = character + length

    return tokens

  def assert_token(self, tokens, text, needle, token_type, modifiers=0, length=None, occurrence=1, delta=0):
    position = position_of(text, needle, occurrence, delta)

    if length is None:
      length = len(needle[delta:].encode("utf-16-le")) // 2

    self.assertEqual(tokens.get((position["line"], position["character"])), (length, token_type, modifiers), needle)

  def assert_no_token(self, tokens, text, needle, occurrence=1):
    position = position_of(text, needle, occurrence)
    self.assertNotIn((position["line"], position["character"]), tokens, needle)

  def test_semantic_tokens_classify_what_the_lexer_and_the_analysis_see(self):
    self.source_file("util.ign", HOVER_UTIL_SOURCE)
    uri = self.source_file("main.ign", SEMANTIC_SOURCE)
    capabilities = self.server.initialize(self.workspace)["capabilities"]
    self.assertEqual(capabilities["semanticTokensProvider"], {
      "legend": {
        "tokenTypes": [
          "namespace", "type", "class", "enum", "struct", "typeParameter", "parameter", "variable", "property",
          "enumMember", "function", "method", "keyword", "modifier", "comment", "string", "number", "operator",
        ],
        "tokenModifiers": ["declaration", "definition", "readonly", "static", "modification", "mutable"],
      },
      "full": True,
    })

    self.open_buffer(uri, SEMANTIC_SOURCE)
    tokens = self.semantic_tokens_at(uri, 2)
    source = SEMANTIC_SOURCE

    self.assert_token(tokens, source, "import", 12)
    self.assert_token(tokens, source, "record", 12)
    self.assert_token(tokens, source, "public", 13)
    self.assert_token(tokens, source, "static", 13)
    self.assert_token(tokens, source, "mut", 13)
    self.assert_token(tokens, source, "i32", 1, 4)
    self.assert_token(tokens, source, "char", 1, 4)
    self.assert_token(tokens, source, "/* A comment", 14, length=43)
    self.assert_token(tokens, source, "/// The origin.", 14)
    self.assert_token(tokens, source, "@packed", 17, length=1)
    self.assert_token(tokens, source, "packed", 12)
    self.assert_token(tokens, source, "sizeOf", 10)
    self.assert_token(tokens, source, "<i64", 17, length=1)
    # A literal covers its source text, quotes included.
    self.assert_token(tokens, source, '"./util"', 15)
    self.assert_token(tokens, source, '"héllo 😀"', 15)
    self.assert_token(tokens, source, "`two\nlines`", 15)
    self.assert_token(tokens, source, "'é'", 16)
    self.assert_token(tokens, source, "-1", 16)
    self.assert_token(tokens, source, "0x1F", 16)
    self.assert_token(tokens, source, "+=", 17)
    self.assert_token(tokens, source, "::println", 17, length=2)
    self.assert_no_token(tokens, source, "{")
    self.assert_no_token(tokens, source, ";")

    self.assert_token(tokens, source, "double", 10)
    self.assert_token(tokens, source, "Io", 0)
    self.assert_token(tokens, source, "x: i32", 8, 1, length=1)
    self.assert_token(tokens, source, "origin(): Point", 11, 1 | 2 | 8, length=6)
    self.assert_token(tokens, source, "FAST,", 9, 1, length=4)
    self.assert_token(tokens, source, "x: 0", 8, length=1)
    self.assert_token(tokens, source, "FAST;", 9, length=4)
    self.assert_token(tokens, source, "x + double", 8, length=1)
    self.assert_token(tokens, source, "LIMIT)", 7, 4, length=5)
    self.finish(3)

  def test_semantic_tokens_classify_every_name_the_analysis_resolved(self):
    # The host classifies only the names its typechecker recorded for hovers
    # (crates/ignis_lsp/src/server.rs:2650), which leaves out declared
    # records, enums, namespaces, locals and parameters, and rejects the
    # non-ASCII identifier, so this test fails against it.
    self.source_file("util.ign", HOVER_UTIL_SOURCE)
    uri = self.source_file("main.ign", SEMANTIC_SOURCE)
    self.server.initialize(self.workspace)
    self.open_buffer(uri, SEMANTIC_SOURCE)
    tokens = self.semantic_tokens_at(uri, 2)
    source = SEMANTIC_SOURCE

    self.assert_token(tokens, source, "Point {\n", 4, 1 | 2, length=5)
    self.assert_token(tokens, source, "Mode {", 3, 1 | 2, length=4)
    self.assert_token(tokens, source, "Shapes {", 0, length=6)
    self.assert_token(tokens, source, "LIMIT:", 7, 1 | 2 | 4, length=5)
    self.assert_token(tokens, source, "twice(value", 10, 1 | 2, length=5)
    self.assert_token(tokens, source, "value:", 6, 1 | 4, length=5)
    self.assert_token(tokens, source, "value *", 6, 4, length=5)
    self.assert_token(tokens, source, "total:", 7, 1 | 32, length=5)
    self.assert_token(tokens, source, "total +=", 7, 32, length=5)
    self.assert_token(tokens, source, "println", 10)
    self.assert_token(tokens, source, "text)", 7, 4, length=4)
    self.assert_token(tokens, source, "origin().x", 11, 8, length=6)
    self.assert_token(tokens, source, "twice(2", 10, length=5)

    broken = "function broken(\n" + source
    self.change(uri, 2, broken)
    moved = self.semantic_tokens_at(uri, 3)
    self.assert_token(moved, broken, "function", 12)
    self.assert_token(moved, broken, "total +=", 7, 32, length=5)
    self.assert_token(moved, broken, "twice(2", 10, length=5)
    self.assert_no_token(moved, broken, "broken")

    unicode_uri = self.source_file("unicode.ign", SEMANTIC_UNICODE_SOURCE)
    self.open_buffer(unicode_uri, SEMANTIC_UNICODE_SOURCE)
    unicode = self.semantic_tokens_at(unicode_uri, 4)
    self.assert_token(unicode, SEMANTIC_UNICODE_SOURCE, "größe:", 7, 1 | 4, length=5)
    self.assert_token(unicode, SEMANTIC_UNICODE_SOURCE, ": i32", 1, 4, length=3, delta=2)
    self.assert_token(unicode, SEMANTIC_UNICODE_SOURCE, "größe;", 7, 4, length=5)

    self.assertIsNone(self.server.semantic_tokens(5, Path(self.workspace, "closed.ign").as_uri()))
    self.finish(6)

  def test_code_actions_remove_an_unused_import(self):
    self.source_file("util.ign", HOVER_UTIL_SOURCE)
    uri = self.source_file("main.ign", CODE_ACTION_SOURCE)
    capabilities = self.server.initialize(self.workspace)["capabilities"]
    self.assertEqual(capabilities["codeActionProvider"], {"codeActionKinds": ["quickfix"], "resolveProvider": False})

    self.open_buffer(uri, CODE_ACTION_SOURCE)
    diagnostics = self.server.published(uri)["diagnostics"]
    unused = [diagnostic for diagnostic in diagnostics if diagnostic.get("code") == "A0123"]
    self.assertEqual(len(unused), 1, diagnostics)

    actions = self.server.code_actions(2, uri, diagnostics)
    self.show("code actions", actions)
    self.assertEqual(actions, [{
      "title": "Remove unused import",
      "kind": "quickfix",
      "diagnostics": unused,
      "edit": {"changes": {uri: [{
        "range": {"start": {"line": 1, "character": 0}, "end": {"line": 2, "character": 0}},
        "newText": "",
      }]}},
    }])

    self.assertEqual(self.server.code_actions(3, uri, []), [])

    multiple = CODE_ACTION_SOURCE.replace("import double", "import double, other")
    self.change(uri, 2, multiple)
    self.assertEqual(self.server.code_actions(4, uri, unused), [])

    notes = Path(self.workspace, "notes.txt").as_uri()
    self.open_buffer(notes, CODE_ACTION_SOURCE)
    self.assertEqual(self.server.code_actions(5, notes, unused), [])
    self.finish(6)

  def test_inlay_hints_show_parameter_names_and_inferred_types(self):
    uri = self.source_file("main.ign", INLAY_SOURCE)
    capabilities = self.server.initialize(self.workspace)["capabilities"]
    self.assertEqual(capabilities["inlayHintProvider"], {"resolveProvider": False})

    self.open_buffer(uri, INLAY_SOURCE)
    hints = self.server.inlay_hints(2, uri, WHOLE_DOCUMENT)
    self.show("inlay hints", hints)
    expected = inlay_hints_of(INLAY_SOURCE)
    self.assertEqual(in_position_order(hints), expected)

    line = INLAY_SOURCE.split("\n")[5]
    byte_column = len(line[:line.index("add(1") + 4].encode("utf-8"))
    self.assertNotEqual(expected[2]["position"]["character"], byte_column)

    calls = {"start": position_of(INLAY_SOURCE, "add(1"), "end": position_of(INLAY_SOURCE, "mode")}
    self.assertEqual(in_position_order(self.server.inlay_hints(3, uri, calls)), expected[2:4])

    before_first_argument = {"start": {"line": 0, "character": 0}, "end": expected[2]["position"]}
    self.assertEqual(in_position_order(self.server.inlay_hints(4, uri, before_first_argument)), expected[:2])

    self.assertIsNone(self.server.inlay_hints(5, Path(self.workspace, "closed.ign").as_uri(), WHOLE_DOCUMENT))
    self.finish(6)

  def test_inlay_hints_after_an_edit_that_breaks_parsing_move_with_the_text(self):
    uri = self.source_file("main.ign", INLAY_SOURCE)
    self.server.initialize(self.workspace)

    self.open_buffer(uri, INLAY_SOURCE)
    self.assertEqual(in_position_order(self.server.inlay_hints(2, uri, WHOLE_DOCUMENT)), inlay_hints_of(INLAY_SOURCE))

    broken = "function broken(\n" + INLAY_SOURCE
    self.change(uri, 2, broken)
    hints = self.server.inlay_hints(3, uri, WHOLE_DOCUMENT)
    self.show("inlay hints after an edit that breaks parsing", hints)
    self.assertEqual(in_position_order(hints), inlay_hints_of(broken))
    self.finish(4)

  def test_unknown_project_keys_are_published_on_the_project_file(self):
    # The build prints C1008 to stderr, which an editor never shows, so the
    # server publishes it on ignis.toml. Editing that file analyzes the
    # project again, and fixing the key clears the warning.
    (Path(self.workspace) / "src").mkdir()
    self.source_file("src/main.ign", FIXED_SOURCE)
    main_uri = (Path(self.workspace) / "src" / "main.ign").resolve().as_uri()
    project_uri = self.source_file("ignis.toml", UNKNOWN_KEY_PROJECT)
    self.server.initialize(self.workspace)

    self.open_buffer(main_uri, FIXED_SOURCE)
    published = self.server.published(project_uri)
    self.show("published for ignis.toml", published)
    self.assertEqual(len(published["diagnostics"]), 1, published)

    diagnostic = published["diagnostics"][0]
    self.assertEqual(diagnostic["code"], "C1008")
    self.assertEqual(diagnostic["severity"], 2)
    self.assertEqual(diagnostic["message"], "unknown key 'nmae' in [package]; did you mean 'name'?")
    self.assertEqual(diagnostic["range"], {"start": {"line": 3, "character": 0}, "end": {"line": 3, "character": 4}})

    self.server.notify("textDocument/didOpen", {
      "textDocument": {"uri": project_uri, "languageId": "toml", "version": 1, "text": UNKNOWN_KEY_PROJECT},
    })
    self.assertEqual(len(self.server.published(project_uri)["diagnostics"]), 1)

    self.server.notify("textDocument/didChange", {
      "textDocument": {"uri": project_uri, "version": 2},
      "contentChanges": [{"text": UNKNOWN_KEY_PROJECT.replace('nmae = "typo"\n', "")}],
    })
    self.assertEqual(self.server.published(project_uri)["diagnostics"], [])
    self.finish(2)

  def test_unknown_std_manifest_keys_are_published_on_the_manifest(self):
    # The std manifest is read from disk, so fixing it clears the warning on
    # the next analysis, which an edit to any Ignis file starts.
    std_path = Path(self.workspace) / "std"
    shutil.copytree(Path(os.environ.get("IGNIS_STD_PATH", REPOSITORY_ROOT / "std")), std_path)
    manifest = std_path / "manifest.toml"
    original = manifest.read_text(encoding="utf-8")
    manifest.write_text("zzz_root_stray = 1\n" + original, encoding="utf-8")
    manifest_uri = manifest.resolve().as_uri()

    self.server.close()
    self.server = LanguageServer(compiler_path(), self.workspace, std_path)
    self.addCleanup(self.server.close)

    uri = self.source_file("main.ign", FIXED_SOURCE)
    self.server.initialize(self.workspace)

    self.open_buffer(uri, FIXED_SOURCE)
    published = self.server.published(manifest_uri)
    self.show("published for manifest.toml", published)
    self.assertEqual(len(published["diagnostics"]), 1, published)

    diagnostic = published["diagnostics"][0]
    self.assertEqual(diagnostic["code"], "B1004")
    self.assertEqual(diagnostic["severity"], 2)
    self.assertEqual(diagnostic["message"], "unknown key 'zzz_root_stray' in [top-level]")
    self.assertEqual(diagnostic["range"]["start"], {"line": 0, "character": 0})

    manifest.write_text(original, encoding="utf-8")
    self.server.notify("textDocument/didChange", {
      "textDocument": {"uri": uri, "version": 2},
      "contentChanges": [{"text": FIXED_SOURCE}],
    })
    self.assertEqual(self.server.published(manifest_uri)["diagnostics"], [])
    self.finish(2)

  def test_errors_answer_bad_messages_and_exit_without_shutdown_fails(self):
    self.server.initialize(self.workspace)

    self.server.request(2, "textDocument/unknownRequest", {})
    self.assertEqual(self.server.response(2)["error"]["code"], -32601)

    self.server.send_raw(b'{"jsonrpc": "2.0", "id": ')
    parse_error = self.server.next_message(lambda message: "error" in message and message.get("id") is None)
    self.assertEqual(parse_error["error"]["code"], -32700)

    self.server.notify("$/unknownNotification", {})
    self.server.request(3, "textDocument/unknownRequest", {})
    self.assertEqual(self.server.response(3)["error"]["code"], -32601)

    self.server.notify("exit")
    self.assertEqual(self.server.wait(), 1)

  def test_an_oversized_message_is_skipped_and_the_session_goes_on(self):
    self.server.initialize(self.workspace)

    self.server.send_raw(b" " * (MAX_MESSAGE_BYTES + 1))
    oversized = self.server.next_message(lambda message: "error" in message and message.get("id") is None)
    self.assertEqual(oversized["error"]["code"], -32600)

    self.server.request(2, "shutdown")
    self.assertIsNone(self.server.response(2)["result"])

    self.server.notify("exit")
    self.assertEqual(self.server.wait(), 0)


if __name__ == "__main__":
  unittest.main()
