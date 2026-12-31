/* Native, single-file FIFO writer.  Copyright (C) 2026 Peter Samarin
 * SPDX-License-Identifier: AGPL-3.0-only */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include <fcntl.h>
#include "ende-archive-storage.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

/* A batch contains SQL statements followed by their bound values.  Batch,
 * SQL and value lengths are big-endian uint32; bytes never enter SQL text. */
struct packet { const uint8_t *p; uint32_t left; };

static uint32_t length(const uint8_t *p)
{
    return ((uint32_t)p[0] << 24) | (p[1] << 16) | (p[2] << 8) | p[3];
}

static int field(struct packet *b, const uint8_t **data, int *size)
{
    if (b->left < 4) return SQLITE_ERROR;
    uint32_t n = length(b->p);
    if (n > b->left-4 || n > INT32_MAX) return SQLITE_ERROR;
    *data = b->p+4;
    *size = (int)n;
    b->p += 4+n;
    b->left -= 4+n;
    return SQLITE_OK;
}

static int bind_value(sqlite3_stmt *q, int i, struct packet *b, struct store *s,
                      sqlite3_int64 *logical)
{
    if (!b->left) return SQLITE_ERROR;
    int type = *b->p++;
    --b->left;
    if (type == 'N') return sqlite3_bind_null(q, i);
    const uint8_t *p;
    int n;
    if (field(b, &p, &n)) return SQLITE_ERROR;
    if (type == 'B') {
        char hash[65];
        *logical += n;
        int rc = store_put(s, p, n, hash);
        return rc ? rc : sqlite3_bind_text(q, i, hash, 64, SQLITE_TRANSIENT);
    }
    if (type == 'D') {
        /* Prefix byte count, base and full SHA-256 addresses, then literal bytes. */
        enum { HEADER = 4+64+64 };
        if (n < HEADER || length(p) > INT32_MAX) return SQLITE_ERROR;
        int prefix = (int)length(p);
        const char *base = (const char *)p+4, *hash = base+64;
        int rc = store_extend(s, base, prefix, p+HEADER, n-HEADER, hash);
        if (rc) return rc;
        *logical += prefix + (n-HEADER);
        return sqlite3_bind_text(q, i, hash, 64, SQLITE_STATIC);
    }
    if (type == 'T') return sqlite3_bind_text(q, i, (const char *)p, n, SQLITE_STATIC);
    char number[64];
    if (n >= (int)sizeof number) return SQLITE_ERROR;
    memcpy(number, p, n);
    number[n] = 0;
    if (type == 'I') return sqlite3_bind_int64(q, i, strtoll(number, NULL, 10));
    if (type == 'F') return sqlite3_bind_double(q, i, strtod(number, NULL));
    return SQLITE_ERROR;
}

static int write_batch(sqlite3 *db, struct packet b, sqlite3_int64 *logical, sqlite3_int64 *stored)
{
    struct store *s = store_open(db);
    if (!s) return SQLITE_ERROR;
    int rc = SQLITE_OK;
    while (b.left && !rc) {
        const uint8_t *sql;
        int n;
        sqlite3_stmt *q = NULL;
        rc = field(&b, &sql, &n);
        if (!rc) rc = sqlite3_prepare_v2(db, (const char *)sql, n, &q, NULL);
        if (!rc && !q) rc = SQLITE_ERROR;
        for (int i = 1; !rc && i <= sqlite3_bind_parameter_count(q); ++i)
            rc = bind_value(q, i, &b, s, logical);
        if (!rc) {
            rc = sqlite3_step(q);
            rc = rc == SQLITE_DONE ? SQLITE_OK : rc;
        }
        sqlite3_finalize(q);
    }
    if (!rc) rc = store_flush(s);
    *stored = store_written(s);
    store_close(s);
    return rc;
}

static int check(sqlite3 *db, const char *sql, int value)
{
    sqlite3_stmt *q = NULL;
    int rc = sqlite3_prepare_v2(db, sql, -1, &q, NULL);
    if (!rc) {
        rc = sqlite3_step(q);
        if (rc == SQLITE_ROW) rc = sqlite3_column_int(q, 0) == value ? SQLITE_OK : SQLITE_ERROR;
    }
    sqlite3_finalize(q);
    return rc;
}

static int open_file(const char *file, sqlite3 **db)
{
    int flags = SQLITE_OPEN_READWRITE;
#ifdef SQLITE_OPEN_NOFOLLOW
    flags |= SQLITE_OPEN_NOFOLLOW;
#endif
    int rc = sqlite3_open_v2(file, db, flags, NULL);
    if (!rc) rc = sqlite3_exec(*db, "PRAGMA trusted_schema=OFF; PRAGMA foreign_keys=ON", NULL, NULL, NULL);
    return rc;
}

static int respond(const char *file, int version, sqlite3 **handle, struct packet b)
{
    int rc = *handle ? SQLITE_OK : open_file(file, handle);
    sqlite3 *db = *handle;
    sqlite3_int64 logical = 0, stored = 0;
    int moved = 0;
    if (!rc) rc = sqlite3_file_control(db, "main", SQLITE_FCNTL_HAS_MOVED, &moved);
    if (!rc && moved) rc = SQLITE_ERROR;
    if (!rc) rc = sqlite3_exec(db, "BEGIN IMMEDIATE", NULL, NULL, NULL);
    if (!rc) rc = check(db, "PRAGMA application_id", 0x454e4445);
    if (!rc) rc = check(db, "PRAGMA user_version", version);
    if (!rc) rc = write_batch(db, b, &logical, &stored);
    if (!rc) {
        rc = sqlite3_exec(db, "COMMIT", NULL, NULL, NULL);
        if (!rc) {
            printf("ok %lld %lld\n", (long long)logical, (long long)stored);
            return 1;
        }
        if (sqlite3_exec(db, "ROLLBACK", NULL, NULL, NULL)) {
            puts("uncertain");
            return 0;
        }
    }
    /* Closing rolls back an unfinished transaction.  A retry reopens the
     * path even when a prior connection became stale or partially opened. */
    sqlite3_close(db);
    *handle = NULL;
    puts(rc == SQLITE_BUSY || rc == SQLITE_LOCKED ? "locked" : "error");
    return 1;
}

int main(int argc, char **argv)
{
    /* Already-running v2 editors pass only the filename. */
    if (argc != 2 && argc != 3) return 1;
    const char *format = argc == 3 ? argv[2] : "2";
    if (strcmp(format, "2") && strcmp(format, "3")) return 1;
    int version = format[0] - '0';
    umask(0077);
#ifdef F_SETPIPE_SZ
    /* Each full pipe can make Emacs wait before retrying a large send.
     * Request more headroom where permitted; correctness never needs it. */
    (void)fcntl(fileno(stdin), F_SETPIPE_SZ, 1024 * 1024);
#endif
    sqlite3 *db = NULL;
    uint8_t header[4];
    while (fread(header, 1, 4, stdin) == 4) {
        uint32_t n = length(header);
        uint8_t *data = malloc(n);
        if (!data || fread(data, 1, n, stdin) != n) { free(data); break; }
        int more = respond(argv[1], version, &db, (struct packet){data, n});
        free(data);
        if (fflush(stdout) || !more) break;
    }
    sqlite3_close(db);
    return 0;
}
