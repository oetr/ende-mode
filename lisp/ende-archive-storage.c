/* Lossless Ende archive codec.  Copyright (C) 2026 Peter Samarin
 * SPDX-License-Identifier: AGPL-3.0-only */
#include "ende-archive-storage.h"
#include <nettle/sha2.h>
#include <string.h>
#include <zstd.h>

enum { MIN_CHUNK = 2048, MAX_CHUNK = 32768, MAX_SLICES = 256 };
enum { RAW, ZSTD };

static void digest(const uint8_t *p, int n, uint8_t out[32])
{
    struct sha256_ctx ctx;
    sha256_init(&ctx);
    sha256_update(&ctx, n, p);
    sha256_digest(&ctx, 32, out);
}

static void address(const uint8_t *p, int n, char out[65])
{
    static const char hex[] = "0123456789abcdef";
    uint8_t h[32];
    digest(p, n, h);
    for (int i = 0; i < 32; ++i) {
        out[2*i] = hex[h[i] >> 4];
        out[2*i+1] = hex[h[i] & 15];
    }
    out[64] = 0;
}

struct slice { sqlite3_int64 blob; int start, size; };
struct store {
    sqlite3 *db;
    sqlite3_stmt *manifest, *find, *insert, *part, *copy;
    sqlite3_int64 written;
    uint64_t gear[256];
    int used, count;
    struct slice pending[MAX_SLICES];
    uint8_t block[MAX_CHUNK], compressed[ZSTD_COMPRESSBOUND(MAX_CHUNK)];
};

void store_close(struct store *s)
{
    if (!s) return;
    sqlite3_finalize(s->manifest);
    sqlite3_finalize(s->find);
    sqlite3_finalize(s->insert);
    sqlite3_finalize(s->part);
    sqlite3_finalize(s->copy);
    sqlite3_free(s);
}

struct store *store_open(sqlite3 *db)
{
    struct store *s = sqlite3_malloc(sizeof *s);
    if (!s) return NULL;
    memset(s, 0, sizeof *s);
    s->db = db;
    /* Generate a fixed Gear table rather than shipping 256 constants. */
    uint64_t x = 1;
    for (int i = 0; i < 256; ++i) {
        x ^= x << 13;
        x ^= x >> 7;
        x ^= x << 17;
        s->gear[i] = x * UINT64_C(0x9e3779b97f4a7c15);
    }
    if (sqlite3_prepare_v2(db, "INSERT INTO main.manifests(hash,size) VALUES(?,?) ON CONFLICT(hash) DO NOTHING", -1, &s->manifest, NULL) ||
        sqlite3_prepare_v2(db, "SELECT id FROM main.chunks WHERE hash=?", -1, &s->find, NULL) ||
        sqlite3_prepare_v2(db, "INSERT INTO main.chunks(hash,size,codec,data) VALUES(?,?,?,?)", -1, &s->insert, NULL) ||
        sqlite3_prepare_v2(db, "INSERT INTO main.parts VALUES(?,?,?,?,?)", -1, &s->part, NULL)) {
        store_close(s);
        return NULL;
    }
    return s;
}

sqlite3_int64 store_written(const struct store *s) { return s->written; }

static int execute(sqlite3_stmt *q, int bind_error)
{
    int rc = bind_error ? bind_error : sqlite3_step(q);
    sqlite3_reset(q);
    sqlite3_clear_bindings(q);
    return rc == SQLITE_DONE ? SQLITE_OK : rc;
}

/* Lookup precedes compression; repeated prefixes cost only a digest and seek. */
static int chunk(struct store *s, const uint8_t *bytes, int n, sqlite3_int64 *id)
{
    uint8_t h[32];
    digest(bytes, n, h);
    int rc = sqlite3_bind_blob(s->find, 1, h, sizeof h, SQLITE_STATIC);
    if (!rc) rc = sqlite3_step(s->find);
    if (rc == SQLITE_ROW) *id = sqlite3_column_int64(s->find, 0);
    sqlite3_reset(s->find);
    sqlite3_clear_bindings(s->find);
    if (rc != SQLITE_DONE) return rc == SQLITE_ROW ? SQLITE_OK : rc;

    size_t len = ZSTD_compress(s->compressed, sizeof s->compressed, bytes, n, 3);
    if (ZSTD_isError(len)) return SQLITE_ERROR;
    int codec = len < (size_t)n ? ZSTD : RAW;
    int size = codec == ZSTD ? (int)len : n;
    sqlite3_stmt *q = s->insert;
    rc = sqlite3_bind_blob(q, 1, h, sizeof h, SQLITE_STATIC);
    if (!rc) rc = sqlite3_bind_int(q, 2, n);
    if (!rc) rc = sqlite3_bind_int(q, 3, codec);
    if (!rc) rc = sqlite3_bind_blob(q, 4, codec == ZSTD ? s->compressed : bytes, size, SQLITE_STATIC);
    rc = execute(q, rc);
    if (!rc) {
        s->written += size;
        *id = sqlite3_last_insert_rowid(s->db);
    }
    return rc;
}

static int part(struct store *s, sqlite3_int64 blob, int ordinal, sqlite3_int64 id, int start, int n)
{
    sqlite3_stmt *q = s->part;
    int rc = sqlite3_bind_int64(q, 1, blob);
    if (!rc) rc = sqlite3_bind_int(q, 2, ordinal);
    if (!rc) rc = sqlite3_bind_int64(q, 3, id);
    if (!rc) rc = sqlite3_bind_int(q, 4, start);
    if (!rc) rc = sqlite3_bind_int(q, 5, n);
    return execute(q, rc);
}

int store_flush(struct store *s)
{
    if (!s->count) return SQLITE_OK;
    sqlite3_int64 id;
    int rc = chunk(s, s->block, s->used, &id);
    for (int i = 0; !rc && i < s->count; ++i) {
        struct slice a = s->pending[i];
        rc = part(s, a.blob, 0, id, a.start, a.size);
    }
    s->count = s->used = 0;
    return rc;
}

static int boundary(const struct store *s, const uint8_t *p, int n)
{
    if (n > MAX_CHUNK) n = MAX_CHUNK;
    uint64_t rolling = 0;
    for (int i = MIN_CHUNK; i < n; ++i) {
        rolling = (rolling << 1) + s->gear[p[i]];
        if (!(rolling >> (64-13))) return i+1;
    }
    return n;
}

static int manifest(struct store *s, const char hash[64], int size)
{
    int rc = sqlite3_bind_text(s->manifest, 1, hash, 64, SQLITE_STATIC);
    if (!rc) rc = sqlite3_bind_int(s->manifest, 2, size);
    return execute(s->manifest, rc);
}

static int chunks(struct store *s, sqlite3_int64 blob, int ordinal, const uint8_t *bytes, int n)
{
    while (n) {
        int len = boundary(s, bytes, n);
        sqlite3_int64 id;
        int rc = chunk(s, bytes, len, &id);
        if (!rc) rc = part(s, blob, ordinal++, id, 0, len);
        if (rc) return rc;
        bytes += len;
        n -= len;
    }
    return SQLITE_OK;
}

/* The producer hashes the entire body before dropping the common prefix.
 * Copy flat chunk references, clipping the last one: reads never chase a
 * chain of older requests.  Reject a missing or incomplete predecessor. */
int store_extend(struct store *s, const char base[64], int prefix,
                 const uint8_t *tail, int n, const char hash[64])
{
    if (prefix < MIN_CHUNK || n < 0 || prefix > INT32_MAX - n) return SQLITE_ERROR;
    int rc = manifest(s, hash, prefix+n);
    if (rc || !sqlite3_changes(s->db)) return rc;
    sqlite3_int64 blob = sqlite3_last_insert_rowid(s->db);
    if (!s->copy) {
        rc = sqlite3_prepare_v2(s->db,
            "INSERT INTO main.parts SELECT ?1,ordinal,chunk,start,min(size,?2-pos) FROM ("
            " SELECT ordinal,chunk,start,size,sum(size) OVER (ORDER BY ordinal)-size AS pos,"
            "        sum(size) OVER () AS total FROM main.parts"
            " WHERE blob=(SELECT id FROM main.manifests WHERE hash=?3 AND size>=?2))"
            " WHERE pos<?2 AND total>=?2", -1, &s->copy, NULL);
        if (rc) return rc;
    }
    rc = sqlite3_bind_int64(s->copy, 1, blob);
    if (!rc) rc = sqlite3_bind_int(s->copy, 2, prefix);
    if (!rc) rc = sqlite3_bind_text(s->copy, 3, base, 64, SQLITE_STATIC);
    rc = execute(s->copy, rc);
    if (rc) return rc;
    int ordinal = sqlite3_changes(s->db);
    if (!ordinal) return SQLITE_CORRUPT;
    return chunks(s, blob, ordinal, tail, n);
}

int store_put(struct store *s, const uint8_t *bytes, int n, char hash[65])
{
    address(bytes, n, hash);
    int rc = manifest(s, hash, n);
    if (rc || !sqlite3_changes(s->db)) return rc;
    sqlite3_int64 blob = sqlite3_last_insert_rowid(s->db);
    if (n < MIN_CHUNK) {
        if (s->count == MAX_SLICES || s->used + n > MAX_CHUNK) {
            rc = store_flush(s);
            if (rc) return rc;
        }
        s->pending[s->count++] = (struct slice){blob, s->used, n};
        if (n) memcpy(s->block+s->used, bytes, n);
        s->used += n;
        return SQLITE_OK;
    }
    return chunks(s, blob, 0, bytes, n);
}

/* A pure aggregate: no SQL callbacks, file access or archive-controlled
 * allocations outside SQLite's heap/length limits. */
struct output { uint8_t *p; int size, used, next; char hash[65]; };

static void unpack(sqlite3_context *ctx, int argc, sqlite3_value **v)
{
    (void)argc;
    struct output *a = sqlite3_aggregate_context(ctx, sizeof *a);
    if (!a) { sqlite3_result_error_nomem(ctx); return; }
    if (!a->p) {
        sqlite3_int64 size = sqlite3_value_int64(v[1]);
        if (size < 0 || size > sqlite3_limit(sqlite3_context_db_handle(ctx), SQLITE_LIMIT_LENGTH, -1)) {
            sqlite3_result_error_toobig(ctx);
            return;
        }
        const unsigned char *h = sqlite3_value_text(v[0]);
        if (!h || sqlite3_value_bytes(v[0]) != 64) goto corrupt;
        memcpy(a->hash, h, 64);
        a->size = (int)size;
        a->p = sqlite3_malloc(size ? (int)size : 1);
        if (!a->p) { sqlite3_result_error_nomem(ctx); return; }
    }
    sqlite3_int64 start = sqlite3_value_int64(v[3]), n = sqlite3_value_int64(v[4]);
    sqlite3_int64 raw = sqlite3_value_int64(v[5]), codec = sqlite3_value_int64(v[6]);
    const uint8_t *data = sqlite3_value_blob(v[7]);
    int len = sqlite3_value_bytes(v[7]);
    if (sqlite3_value_int64(v[2]) != a->next++ || raw < 0 || raw > MAX_CHUNK ||
        start < 0 || start > raw || n < 0 || n > raw-start || n > a->size-a->used ||
        len > MAX_CHUNK || (!data && len)) goto corrupt;
    uint8_t block[MAX_CHUNK];
    if (codec == ZSTD) {
        if (!len || ZSTD_decompress(block, raw, data, len) != (size_t)raw) goto corrupt;
        data = block;
    } else if (codec != RAW || len != raw) goto corrupt;
    if (n) memcpy(a->p+a->used, data+start, n);
    a->used += (int)n;
    return;
corrupt:
    sqlite3_result_error(ctx, "Invalid Ende chunk", -1);
}

static void finish(sqlite3_context *ctx)
{
    struct output *a = sqlite3_aggregate_context(ctx, 0);
    char hash[65];
    if (a && a->p && a->used == a->size) {
        address(a->p, a->size, hash);
        if (!memcmp(hash, a->hash, 64)) {
            sqlite3_result_blob(ctx, a->p, a->size, sqlite3_free);
            return;
        }
    }
    if (a) sqlite3_free(a->p);
    sqlite3_result_error(ctx, "Invalid Ende blob length or hash", -1);
}

int archive_reader(sqlite3 *db)
{
    return sqlite3_create_function(db, "ende_unpack", 8, SQLITE_UTF8 | SQLITE_INNOCUOUS,
                                   NULL, NULL, unpack, finish);
}

/* Only a trusted migration/fixture connection gets the direct-only writer. */
static void put(sqlite3_context *ctx, int argc, sqlite3_value **v)
{
    (void)argc;
    sqlite3 *db = sqlite3_context_db_handle(ctx);
    if (sqlite3_get_autocommit(db) || sqlite3_value_type(*v) == SQLITE_NULL) {
        sqlite3_result_error(ctx, "Expected blob in archive transaction", -1);
        return;
    }
    struct store *s = store_open(db);
    if (!s) { sqlite3_result_error(ctx, "Cannot open Ende store", -1); return; }
    const uint8_t *bytes = sqlite3_value_blob(*v);
    int n = sqlite3_value_bytes(*v);
    char hash[65];
    int rc = store_put(s, bytes ? bytes : (const uint8_t *)"", n, hash);
    if (!rc) rc = store_flush(s);
    store_close(s);
    if (rc) sqlite3_result_error_code(ctx, rc);
    else sqlite3_result_text(ctx, hash, 64, SQLITE_TRANSIENT);
}

/* One bounded keyset page per transaction.  The greatest manifest hash is
 * the checkpoint; it advances atomically with every slice of every blob. */
static void import_page(sqlite3_context *ctx, int argc, sqlite3_value **v)
{
    (void)argc;
    sqlite3 *db = sqlite3_context_db_handle(ctx);
    if (sqlite3_get_autocommit(db)) {
        sqlite3_result_error(ctx, "Expected archive migration transaction", -1);
        return;
    }
    struct store *s = store_open(db);
    if (!s) { sqlite3_result_error(ctx, "Cannot open Ende store", -1); return; }
    sqlite3_stmt *rows = NULL;
    int rc = sqlite3_prepare_v2(db,
        "SELECT hash,bytes FROM archive.blobs WHERE hash>? ORDER BY hash LIMIT 4096",
        -1, &rows, NULL);
    if (!rc) rc = sqlite3_bind_value(rows, 1, *v);
    sqlite3_int64 total = 0;
    int count = 0;
    while (!rc && total < 16*1024*1024) {
        rc = sqlite3_step(rows);
        if (rc == SQLITE_DONE) { rc = SQLITE_OK; break; }
        if (rc != SQLITE_ROW) break;
        if (sqlite3_column_type(rows, 0) != SQLITE_TEXT ||
            sqlite3_column_type(rows, 1) != SQLITE_BLOB) {
            rc = SQLITE_CORRUPT;
            break;
        }
        const uint8_t *h = sqlite3_column_text(rows, 0);
        const uint8_t *bytes = sqlite3_column_blob(rows, 1);
        int n = sqlite3_column_bytes(rows, 1);
        if (!h || sqlite3_column_bytes(rows, 0) != 64 || (!bytes && n)) {
            rc = SQLITE_CORRUPT;
            break;
        }
        char hash[65];
        rc = store_put(s, bytes ? bytes : (const uint8_t *)"", n, hash);
        if (!rc && memcmp(h, hash, 64)) rc = SQLITE_CORRUPT;
        total += n;
        ++count;
    }
    sqlite3_finalize(rows);
    if (!rc) rc = store_flush(s);
    store_close(s);
    if (rc) sqlite3_result_error_code(ctx, rc);
    else sqlite3_result_int(ctx, count);
}

int archive_writer(sqlite3 *db)
{
    int flags = SQLITE_UTF8 | SQLITE_DIRECTONLY;
    int rc = sqlite3_create_function(db, "ende_store", 1, flags, NULL, put, NULL, NULL);
    if (!rc) rc = sqlite3_create_function(db, "ende_import", 1, flags, NULL, import_page, NULL, NULL);
    return rc;
}

int sqlite3_extension_init(sqlite3 *db, char **error, const sqlite3_api_routines *api)
{
    (void)error;
    (void)api;
    return archive_reader(db);
}
