"""SQLite authorizer for the activity-plot Emacs helper. SQL arrives on stdin."""

# Copyright (C) 2026 Peter Samarin
# SPDX-License-Identifier: AGPL-3.0-only

import json
import re
import sqlite3
import sys
import time
from contextlib import closing
from pathlib import Path


MAX_SQL = 32 * 1024
MAX_OUTPUT = 32 * 1024
MAX_ROWS = 500
SECONDS = 10
SQLITE_INNOCUOUS = 0x200000  # sqlite3.h: safe even in untrusted schema objects


def decoder(db, version):
    """Enable only the checkout's decoder and return its verified logical views."""
    directory = Path(__file__).resolve().parents[3] / "lisp"
    views = {"blobs": "storage"}
    if version == 3:
        views["messages"] = "messages"
    for name, schema in views.items():
        ddl = (directory / f"ende-archive-{schema}.sql").read_text(encoding="utf-8")
        start = ddl.index(f"CREATE VIEW {name}")
        expected = ddl[start:ddl.index(";", start)]
        row = db.execute("SELECT sql FROM main.sqlite_master WHERE type='view' AND name=?", (name,)).fetchone()
        if row != (expected,):
            raise ValueError(f"unsupported Ende {name} view")
    try:
        db.enable_load_extension(True)
        try:
            db.load_extension(str(directory / "ende-archive-codec.so"))
        finally:
            db.enable_load_extension(False)
    except (AttributeError, sqlite3.Error) as err:
        raise ValueError(f"Ende v{version} needs make archive and Python SQLite extension support") from err
    return views.keys()


def restrict(db, views):
    """Permit ordinary tables, innocuous built-ins and the verified views."""
    # sqlite_master normalizes the opening CREATE TABLE keywords. Do not
    # authorize virtual tables, including table-valued PRAGMAs or extensions.
    tables = {name for name, in db.execute(
        "SELECT name FROM main.sqlite_master WHERE type='table' AND sql GLOB 'CREATE TABLE *'"
    )} | {"sqlite_master", "sqlite_schema"}
    tables.update(views)
    compressed = "blobs" in views
    # Use a real PRAGMA, not a table name that a schema object can shadow.
    # The authorizer sees the name, not the arity. Check *all* overloads.
    functions, unsafe = set(), set()
    for name, builtin, _, _, _, flags in db.execute("PRAGMA function_list"):
        (functions if builtin and flags & SQLITE_INNOCUOUS else unsafe).add(name.lower())
    functions -= unsafe

    payload_reads = []

    def authorize(action, table, column, database, source):
        if action in (sqlite3.SQLITE_SELECT, 33):  # SQLITE_RECURSIVE in sqlite3.h
            return sqlite3.SQLITE_OK
        if action == sqlite3.SQLITE_READ and table in tables and (
            database == "main" or (database is None and column == "")
        ):  # SQLite can omit the database for count(*)'s column-less read.
            if compressed and table == "blobs" and column == "bytes":
                payload_reads.append(source)
            return sqlite3.SQLITE_OK
        if action == sqlite3.SQLITE_FUNCTION:
            if column.lower() in functions or (compressed and source == "blobs" and column.lower() == "ende_unpack"):
                return sqlite3.SQLITE_OK
        return sqlite3.SQLITE_DENY

    db.set_authorizer(authorize)
    return payload_reads


# Keep strings, quoted identifiers, parameters and comments opaque.  Recognize
# only direct length([alias.]bytes) calls; leave other SQL to the ordinary view.
TOKEN = re.compile(r'''--[^\n]*|/\*.*?(?:\*/|\Z)|'(?:''|[^'])*'|"(?:""|[^"])*"|
                      `(?:``|[^`])*`|\[[^\]]*\]|[$:@][\w$]+(?:\([^)]*\))?|
                      [\w$\x80-\U0010ffff]+|\S''', re.VERBOSE | re.DOTALL)


def size_query(sql):
    """Use a two-column manifest projection for length-only scans of blobs."""
    if "__ende_size" in sql.lower():
        return sql, {}
    tokens = [m for m in TOKEN.finditer(sql) if not m[0].startswith(("--", "/*"))]
    words = [(m[0][1:-1] if m[0][0] in '"[`' else m[0]).lower() for m in tokens]
    if not words or words[0] not in ("select", "with") or "blobs" not in words:
        return sql, {}
    # Never substitute a size for an implicit read of the payload itself.
    edits, labels = [], {}
    for i, word in enumerate(words):
        if word == "natural" or (word == "*" and words[max(0, i-2):i] != ["count", "("]):
            return sql, {}
        if word == "main" and words[i+1:i+3] == [".", "blobs"] and words[i-1] in ("from", "join"):
            edits.append((tokens[i].start(), tokens[i+2].start(), ""))
        if word != "bytes" or words[i-1] == "as":
            continue
        start = i - 4 if words[i-1] == "." else i - 2
        if start < 0 or words[start:start+2] != ["length", "("] or words[i+1:i+2] != [")"]:
            return sql, {}
        left, right = tokens[start].start(), tokens[i+1].end()
        qualifier = sql[tokens[start+2].start():tokens[i].start()]
        # Unary + removes column affinity, just like the original function.
        expr = f"(+{qualifier}[__ende_size]/*{len(labels)}*/)"
        edits.append((left, right, expr))
        labels[expr] = sql[left:right]
    if not labels:
        return sql, {}
    for start, end, text in reversed(edits):
        sql = sql[:start] + text + sql[end:]
    # Let SQLite resolve aliases and joins.  The fresh name cannot bind to a
    # caller's unrelated bytes column.  Discourage materializing self-joins.
    hint = "NOT MATERIALIZED " if sqlite3.sqlite_version_info >= (3, 35) else ""
    view = f"blobs AS {hint}(SELECT hash,size AS [__ende_size] FROM main.manifests)"
    if words[0] == "with":
        pos = tokens[1 if words[1] == "recursive" else 0].end()
        return sql[:pos] + " " + view + "," + sql[pos:], labels
    return "WITH " + view + " " + sql, labels


def result(cursor, labels):
    """Buffer a bounded result: nothing has been printed if any check fails."""
    out = bytearray()

    def add(text):
        encoded = text.encode("utf-8")
        if len(out) + len(encoded) > MAX_OUTPUT:
            raise ValueError(f"result exceeds {MAX_OUTPUT} bytes; aggregate or narrow the query")
        out.extend(encoded)

    def compact(value):
        return json.dumps(value, ensure_ascii=False, allow_nan=False, separators=(",", ":"))

    if cursor.description is None:
        raise ValueError("expected one read-only query returning columns")
    names = [c[0] for c in cursor.description]
    for expr, original in labels.items():
        names = [name.replace(expr, original) for name in names]
    add('{"columns":' + compact(names) + ',"rows":[')
    for i, row in enumerate(cursor):
        if i >= MAX_ROWS:
            raise ValueError(f"result exceeds {MAX_ROWS} rows; aggregate or narrow the query")
        if any(isinstance(v, bytes) for v in row):
            raise ValueError("raw BLOB result; select a measurement such as length(bytes)")
        if any(isinstance(v, str) and len(v) > MAX_OUTPUT for v in row):
            raise ValueError(f"result exceeds {MAX_OUTPUT} bytes; aggregate or narrow the query")
        add(("," if i else "") + compact(row))
    add("]}\n")
    return out


def query(path, app_id, version, sql, params):
    if not isinstance(params, list):
        raise ValueError("SQL parameters must be a JSON array")
    uri = Path(path).as_uri() + "?mode=ro&cache=private"  # do not ignore committed WAL
    with closing(sqlite3.connect(uri, uri=True, timeout=1, cached_statements=0)) as db:
        db.execute("PRAGMA trusted_schema=OFF")
        db.execute("PRAGMA query_only=ON")
        db.execute("PRAGMA temp_store=MEMORY")
        heap = db.execute("PRAGMA hard_heap_limit=134217728").fetchone()
        if not heap or not 0 < heap[0] <= 134217728:
            raise ValueError("SQLite could not enforce the query memory budget")
        if hasattr(db, "setlimit"):  # additional per-statement limits on Python 3.11+
            db.setlimit(sqlite3.SQLITE_LIMIT_ATTACHED, 0)
            db.setlimit(sqlite3.SQLITE_LIMIT_LENGTH, 8 * 1024 * 1024)
            db.setlimit(sqlite3.SQLITE_LIMIT_COLUMN, 64)
        db.execute("BEGIN")
        actual = db.execute("PRAGMA user_version").fetchone()[0]
        if (db.execute("PRAGMA application_id").fetchone()[0] != app_id
                or actual not in (1, 2, 3) or actual > version):
            raise ValueError("not a supported Ende activity archive")
        views = decoder(db, actual) if actual >= 2 else ()
        payload_reads = restrict(db, views)
        deadline = time.monotonic() + SECONDS
        db.set_progress_handler(lambda: time.monotonic() >= deadline, 1000)
        try:
            if actual >= 2:
                fast, labels = size_query(sql)
                if labels:
                    # Authorize the original and check SQLite resolved every
                    # candidate to blobs.bytes, not e.g. a correlated alias.
                    db.execute("EXPLAIN " + sql, params)
                    if len(payload_reads) == len(labels):
                        try:
                            db.execute("EXPLAIN " + fast, params)
                        except sqlite3.OperationalError:  # shadowing CTE etc.
                            pass
                        else:
                            return result(db.execute(fast, params), labels)
            return result(db.execute(sql, params), {})  # execute rejects a second statement
        except sqlite3.Error as err:
            if time.monotonic() >= deadline:
                raise ValueError(f"SQL execution exceeded {SECONDS} seconds") from err
            raise


if __name__ == "__main__":
    try:
        if sys.version_info < (3, 8) or sqlite3.sqlite_version_info < (3, 31):
            raise ValueError(f"need Python 3.8+ with SQLite 3.31+; found "
                             f"{sys.version.split()[0]} / {sqlite3.sqlite_version}")
        sql = sys.stdin.buffer.read(MAX_SQL + 1)
        if len(sql) > MAX_SQL:
            raise ValueError(f"SQL exceeds {MAX_SQL} bytes")
        sys.stdout.buffer.write(query(sys.argv[1], int(sys.argv[2]), int(sys.argv[3]),
                                      sql.decode("utf-8"), json.loads(sys.argv[4])))
    except MemoryError:
        sys.exit("SQLite memory budget exceeded")
    except (sqlite3.Error, sqlite3.Warning, ValueError, OverflowError, OSError) as err:
        sys.exit(str(err))
