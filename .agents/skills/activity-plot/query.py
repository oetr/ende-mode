"""SQLite authorizer for the activity-plot Emacs helper. SQL arrives on stdin."""

# Copyright (C) 2026 Peter Samarin
# SPDX-License-Identifier: AGPL-3.0-only

import json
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


def decoder(db):
    """Enable only the checkout's decoder and its exact logical view."""
    directory = Path(__file__).resolve().parents[3] / "lisp"
    ddl = (directory / "ende-archive-storage.sql").read_text(encoding="utf-8")
    expected = ddl[ddl.index("CREATE VIEW blobs"):].strip().rstrip(";")
    if db.execute("SELECT sql FROM main.sqlite_master WHERE type='view' AND name='blobs'").fetchone() != (expected,):
        raise ValueError("unsupported Ende blobs view")
    try:
        db.enable_load_extension(True)
        try:
            db.load_extension(str(directory / "ende-archive-codec.so"))
        finally:
            db.enable_load_extension(False)
    except (AttributeError, sqlite3.Error) as err:
        raise ValueError("Ende v2 needs make archive and Python SQLite extension support") from err


def restrict(db, compressed):
    """Permit ordinary tables, innocuous built-ins and the fixed v2 view."""
    # sqlite_master normalizes the opening CREATE TABLE keywords. Do not
    # authorize virtual tables, including table-valued PRAGMAs or extensions.
    tables = {name for name, in db.execute(
        "SELECT name FROM main.sqlite_master WHERE type='table' AND sql GLOB 'CREATE TABLE *'"
    )} | {"sqlite_master", "sqlite_schema"}
    if compressed:
        tables.add("blobs")
    # Use a real PRAGMA, not a table name that a schema object can shadow.
    # The authorizer sees the name, not the arity. Check *all* overloads.
    functions, unsafe = set(), set()
    for name, builtin, _, _, _, flags in db.execute("PRAGMA function_list"):
        (functions if builtin and flags & SQLITE_INNOCUOUS else unsafe).add(name.lower())
    functions -= unsafe

    def authorize(action, table, column, database, source):
        if action in (sqlite3.SQLITE_SELECT, 33):  # SQLITE_RECURSIVE in sqlite3.h
            return sqlite3.SQLITE_OK
        if action == sqlite3.SQLITE_READ and table in tables and (
            database == "main" or (database is None and column == "")
        ):  # SQLite can omit the database for count(*)'s column-less read.
            return sqlite3.SQLITE_OK
        if action == sqlite3.SQLITE_FUNCTION:
            if column.lower() in functions or (compressed and source == "blobs" and column.lower() == "ende_unpack"):
                return sqlite3.SQLITE_OK
        return sqlite3.SQLITE_DENY

    db.set_authorizer(authorize)


def result(cursor):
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
    add('{"columns":' + compact([c[0] for c in cursor.description]) + ',"rows":[')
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
        if db.execute("PRAGMA application_id").fetchone()[0] != app_id or actual not in (1, version):
            raise ValueError("not a supported Ende activity archive")
        if actual == 2:
            decoder(db)
        restrict(db, actual == 2)
        deadline = time.monotonic() + SECONDS
        db.set_progress_handler(lambda: time.monotonic() >= deadline, 1000)
        try:
            return result(db.execute(sql, params))  # execute rejects a second statement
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
