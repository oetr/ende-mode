/* Read-only batch queries.  Copyright (C) 2026 Peter Samarin
 * SPDX-License-Identifier: AGPL-3.0-only */
#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L
#endif
#include "ende-archive-query.h"
#include "ende-archive-storage.h"
#include <math.h>
#include <string.h>
#include <time.h>

enum {
    MAX_SQL = 32768, MAX_OUTPUT = 32768, MAX_ROWS = 500, MAX_COLUMNS = 64,
    MAX_VALUE = 8 * 1024 * 1024, MAX_HEAP = 128 * 1024 * 1024, SECONDS = 10
};

enum kind { MAIN, ANALYTICS, UNVERIFIED_VIEW, BUILTIN, UNSAFE };
struct name { struct name *next; enum kind kind; char text[]; };
struct query {
    emacs_env *env;
    emacs_value nil;
    sqlite3 *db;
    struct name *names;
    const char *error;
    struct timespec deadline;
    bool expired, compressed, allow_decoder;
    int payload_reads, remaining;
};

static bool fail(struct query *q, const char *message)
{
    q->error = message;
    return false;
}

static bool pending(emacs_env *env)
{
    return env->non_local_exit_check(env) != emacs_funcall_exit_return;
}

/* SQLite permits arbitrary bytes in TEXT, but make_string requires UTF-8. */
static bool utf8(const char *text, size_t n)
{
    const unsigned char *p = (const unsigned char *)text, *end = p+n;
    while (p < end) {
        unsigned c = *p++;
        if (c < 0x80) continue;
        if (c < 0xc2 || c > 0xf4) return false;
        int more = c < 0xe0 ? 1 : c < 0xf0 ? 2 : 3;
        if (end-p < more || (c == 0xe0 && *p < 0xa0) || (c == 0xed && *p >= 0xa0) ||
            (c == 0xf0 && *p < 0x90) || (c == 0xf4 && *p >= 0x90)) return false;
        while (more--) if ((*p++ & 0xc0) != 0x80) return false;
    }
    return true;
}

/* Only a bound parameter can contain embedded NULs. */
static char *string(struct query *q, emacs_value value, int *length)
{
    emacs_env *env = q->env;
    ptrdiff_t size = 0;
    if (!env->copy_string_contents(env, value, NULL, &size)) return NULL;
    if (size <= 0 || size-1 > MAX_VALUE) {
        fail(q, "SQL value too large");
        return NULL;
    }
    char *s = sqlite3_malloc((int)size);
    if (!s) {
        fail(q, "SQLite memory budget exceeded");
        return NULL;
    }
    if (!env->copy_string_contents(env, value, s, &size) || !utf8(s, size-1) ||
        (!length && memchr(s, 0, size-1))) {
        sqlite3_free(s);
        fail(q, "invalid UTF-8 or embedded NUL");
        return NULL;
    }
    if (length) *length = (int)size-1;
    return s;
}

static int timeout(void *context)
{
    struct query *q = context;
    struct timespec now;
    if (clock_gettime(CLOCK_MONOTONIC, &now) || now.tv_sec > q->deadline.tv_sec ||
        (now.tv_sec == q->deadline.tv_sec && now.tv_nsec >= q->deadline.tv_nsec))
        q->expired = true;
    return q->expired;
}

static bool remember(struct query *q, enum kind kind, const char *text)
{
    struct name *entry = sqlite3_malloc64(sizeof *entry + strlen(text) + 1);
    if (!entry) return fail(q, "SQLite memory budget exceeded");
    entry->kind = kind;
    strcpy(entry->text, text);
    entry->next = q->names;
    q->names = entry;
    return true;
}

static bool listed(struct query *q, enum kind kind, const char *text)
{
    for (struct name *p = q->names; p; p = p->next)
        if (p->kind == kind && !sqlite3_stricmp(p->text, text)) return true;
    return false;
}

static int authorize(void *context, int action, const char *table, const char *column,
                     const char *schema, const char *source)
{
    struct query *q = context;
    /* A flattened view need not produce a READ of the view itself. */
    if (source && listed(q, UNVERIFIED_VIEW, source)) return SQLITE_DENY;
    if (action == SQLITE_SELECT || action == SQLITE_RECURSIVE) return SQLITE_OK;
    if (action == SQLITE_READ && table && column) {
        /* SQLite can omit the schema for count(*)'s column-less read. */
        if (!schema && !*column && (listed(q, MAIN, table) || listed(q, ANALYTICS, table)))
            return SQLITE_OK;
        if (schema && !strcmp(schema, "main") && listed(q, MAIN, table)) {
            if (!strcmp(table, "blobs") && !strcmp(column, "bytes")) ++q->payload_reads;
            return SQLITE_OK;
        }
        if (schema && !strcmp(schema, "analytics") && listed(q, ANALYTICS, table))
            return SQLITE_OK;
    }
    if (action == SQLITE_FUNCTION && column) {
        /* SQLite identifies functions by name only, not by overload. */
        if (listed(q, BUILTIN, column) && !listed(q, UNSAFE, column)) return SQLITE_OK;
        if (q->allow_decoder && source && !strcmp(source, "blobs") &&
            !sqlite3_stricmp(column, "ende_unpack")) return SQLITE_OK;
    }
    return SQLITE_DENY;
}

static bool functions(struct query *q)
{
    sqlite3_stmt *s;
    /* Use the pragma itself: a database object can shadow pragma_function_list. */
    if (sqlite3_prepare_v2(q->db, "PRAGMA function_list", -1, &s, NULL)) return false;
    if (sqlite3_column_count(s) < 6) {
        sqlite3_finalize(s);
        return fail(q, "SQLite cannot report function safety flags");
    }
    int rc;
    while ((rc = sqlite3_step(s)) == SQLITE_ROW) {
        const char *name = (const char *)sqlite3_column_text(s, 0);
        bool safe = sqlite3_column_int(s, 1) && (sqlite3_column_int(s, 5) & SQLITE_INNOCUOUS);
        if (!name || !remember(q, safe ? BUILTIN : UNSAFE, name)) break;
    }
    sqlite3_finalize(s);
    return rc == SQLITE_DONE;
}

static bool header(sqlite3 *db, const char *schema, const char *key, intmax_t expected)
{
    char sql[64];
    sqlite3_snprintf(sizeof sql, sql, "PRAGMA %s.%s", schema, key);
    sqlite3_stmt *s = NULL;
    bool ok = !sqlite3_prepare_v2(db, sql, -1, &s, NULL) && sqlite3_step(s) == SQLITE_ROW &&
              sqlite3_column_int64(s, 0) == expected;
    sqlite3_finalize(s);
    return ok;
}

static bool view(struct query *q, enum kind kind, const char *check, emacs_value pair)
{
    emacs_env *env = q->env;
    char *name = string(q, env->vec_get(env, pair, 0), NULL);
    char *ddl = string(q, env->vec_get(env, pair, 1), NULL);
    sqlite3_stmt *s = NULL;
    bool ok = name && ddl && !sqlite3_prepare_v2(q->db, check, -1, &s, NULL) &&
              !sqlite3_bind_text(s, 1, name, -1, SQLITE_STATIC) &&
              !sqlite3_bind_text(s, 2, ddl, -1, SQLITE_STATIC) &&
              sqlite3_step(s) == SQLITE_ROW && remember(q, kind, name);
    sqlite3_finalize(s);
    sqlite3_free(name);
    sqlite3_free(ddl);
    return ok || fail(q, "unsupported Ende database view");
}

static bool objects(struct query *q, enum kind kind, emacs_value spec, intmax_t version)
{
    emacs_env *env = q->env;
    const char *schema = kind == MAIN ? "main" : "analytics";
    intmax_t id = env->extract_integer(env, env->vec_get(env, spec, 1));
    emacs_value views = env->vec_get(env, spec, 3);
    ptrdiff_t n = env->vec_size(env, views);
    if (pending(env)) return false;
    if (sqlite3_db_readonly(q->db, schema) != 1 ||
        !header(q->db, schema, "application_id", id) ||
        !header(q->db, schema, "user_version", version))
        return fail(q, kind == MAIN ? "not a supported Ende activity archive" :
                                      "not a supported Ende analytics database");
    char sql[192];
    sqlite3_snprintf(sizeof sql, sql,
        "SELECT 1 FROM %s.sqlite_master WHERE type='view' AND name=? AND sql=?", schema);
    for (ptrdiff_t i = 0; i < n; ++i)
        if (!view(q, kind, sql, env->vec_get(env, views, i))) return false;
    if (kind == MAIN && ((version >= 2 && !listed(q, MAIN, "blobs")) ||
                         (version == 3 && !listed(q, MAIN, "messages"))))
        return fail(q, "missing required Ende archive view");

    sqlite3_snprintf(sizeof sql, sql,
        "SELECT name,type='view' FROM %s.sqlite_master WHERE type='view'"
        " OR (type='table' AND sql GLOB 'CREATE TABLE *')", schema);
    sqlite3_stmt *s;
    if (sqlite3_prepare_v2(q->db, sql, -1, &s, NULL)) return false;
    int rc;
    while ((rc = sqlite3_step(s)) == SQLITE_ROW) {
        const char *name = (const char *)sqlite3_column_text(s, 0);
        if (!name || strlen(name) != (size_t)sqlite3_column_bytes(s, 0)) break;
        bool is_view = sqlite3_column_int(s, 1);
        if (is_view && listed(q, kind, name)) continue;
        if (!remember(q, is_view ? UNVERIFIED_VIEW : kind, name)) break;
    }
    sqlite3_finalize(s);
    return rc == SQLITE_DONE && remember(q, kind, "sqlite_master") && remember(q, kind, "sqlite_schema");
}

static bool attach(struct query *q, emacs_value spec)
{
    emacs_env *env = q->env;
    char *uri = string(q, env->vec_get(env, spec, 0), NULL);
    if (!uri) return false;
    const char *options = strchr(uri, '?');
    sqlite3_stmt *s = NULL;
    bool ok = !strncmp(uri, "file:/", 6) && !strchr(uri, '#') && options &&
              !strcmp(options, "?mode=ro&cache=private") &&
              !sqlite3_prepare_v2(q->db, "ATTACH DATABASE ? AS analytics", -1, &s, NULL) &&
              !sqlite3_bind_text(s, 1, uri, -1, SQLITE_STATIC) && sqlite3_step(s) == SQLITE_DONE;
    sqlite3_finalize(s);
    sqlite3_free(uri);
    return ok || fail(q, "cannot attach read-only Ende analytics database");
}

static bool origin(struct query *q, const char *file, intmax_t version)
{
    sqlite3_stmt *s = NULL;
    const char *sql = "SELECT archive,format FROM analytics.origin LIMIT 2";
    bool ok = listed(q, ANALYTICS, "origin") &&
              !sqlite3_prepare_v3(q->db, sql, -1, SQLITE_PREPARE_NO_VTAB, &s, NULL) &&
              sqlite3_step(s) == SQLITE_ROW && sqlite3_column_type(s, 0) == SQLITE_TEXT &&
              sqlite3_column_type(s, 1) == SQLITE_INTEGER && sqlite3_column_int64(s, 1) == version;
    if (ok) {
        const unsigned char *path = sqlite3_column_text(s, 0);
        ok = path && (size_t)sqlite3_column_bytes(s, 0) == strlen(file) &&
             !memcmp(file, path, strlen(file)) && sqlite3_step(s) == SQLITE_DONE;
    }
    sqlite3_finalize(s);
    return ok || fail(q, "not a supported analytics database for this Ende archive");
}

static bool open_reader(struct query *q, const char *file, emacs_value main, emacs_value analytics)
{
    emacs_env *env = q->env;
    bool attached = env->is_not_nil(env, analytics);
    intmax_t version = env->extract_integer(env, env->vec_get(env, main, 2));
    intmax_t format = attached ? env->extract_integer(env, env->vec_get(env, analytics, 2)) : 0;
    if (pending(env)) return false;
    if (file[0] != '/' || version < 1 || version > 3)
        return fail(q, "not a supported Ende activity archive");
    q->compressed = version >= 2;
    int flags = SQLITE_OPEN_READONLY | SQLITE_OPEN_PRIVATECACHE | SQLITE_OPEN_URI;
#ifdef SQLITE_OPEN_NOFOLLOW
    flags |= SQLITE_OPEN_NOFOLLOW;
#endif
    if (sqlite3_open_v2(file, &q->db, flags, NULL)) return false;
    sqlite3 *db = q->db;
    if (!sqlite3_memory_used()) return fail(q, "SQLite memory accounting disabled");
    if (clock_gettime(CLOCK_MONOTONIC, &q->deadline)) return fail(q, "no monotonic clock");
    q->deadline.tv_sec += SECONDS;
    sqlite3_progress_handler(db, 1000, timeout, q);
    if (sqlite3_busy_timeout(db, 1000) || sqlite3_db_config(db, SQLITE_DBCONFIG_TRUSTED_SCHEMA, 0, NULL) ||
        sqlite3_exec(db, "PRAGMA query_only=ON; PRAGMA temp_store=MEMORY", NULL, NULL, NULL) ||
        (attached && !attach(q, analytics))) return false;
    sqlite3_limit(db, SQLITE_LIMIT_ATTACHED, 0);
    sqlite3_limit(db, SQLITE_LIMIT_LENGTH, MAX_VALUE);
    sqlite3_limit(db, SQLITE_LIMIT_COLUMN, MAX_COLUMNS);
    /* Hold these same snapshots through preparation and the last result row. */
    return !sqlite3_exec(db, "BEGIN", NULL, NULL, NULL) &&
           objects(q, MAIN, main, version) && (!attached || objects(q, ANALYTICS, analytics, format)) &&
           (version == 1 || !archive_reader(db)) && functions(q) &&
           !sqlite3_set_authorizer(db, authorize, q) && (!attached || origin(q, file, version));
}

/* Only whitespace and comments may follow the terminating semicolon. */
static bool end_of_sql(const char *p)
{
    while (*p) {
        p += strspn(p, " \r\n\t\f");
        if (p[0] == '-' && p[1] == '-') p += strcspn(p, "\n");
        else if (p[0] == '/' && p[1] == '*') {
            p = strstr(p+2, "*/");
            if (!p) return true;
            p += 2;
        } else return !*p;
    }
    return true;
}

static bool prepare(struct query *q, const char *sql, sqlite3_stmt **s)
{
    /* A CTE called blobs also reports "blobs" as its source.  Fail closed
     * if caller SQL contains both WITH and the decoder's name. */
    q->allow_decoder = q->compressed && (sqlite3_strlike("%with%", sql, 0) ||
                                         sqlite3_strlike("%ende\\_unpack%", sql, '\\'));
    const char *tail;
    if (sqlite3_prepare_v3(q->db, sql, -1, SQLITE_PREPARE_NO_VTAB, s, &tail)) return false;
    if (!*s || !sqlite3_stmt_readonly(*s) || !sqlite3_column_count(*s))
        return fail(q, "expected one read-only query returning columns");
    return end_of_sql(tail) || fail(q, "expected one statement");
}

static bool bind_params(struct query *q, sqlite3_stmt *s, emacs_value params)
{
    emacs_env *env = q->env;
    int n = sqlite3_bind_parameter_count(s);
    if (env->vec_size(env, params) != n) return fail(q, "wrong number of SQL parameters");
    emacs_value integer = env->intern(env, "integer"), real = env->intern(env, "float");
    emacs_value text = env->intern(env, "string");
    for (int i = 1; i <= n; ++i) {
        emacs_value v = env->vec_get(env, params, i-1), type = env->type_of(env, v);
        if (pending(env)) return false;
        int rc;
        if (!env->is_not_nil(env, v)) rc = sqlite3_bind_null(s, i);
        else if (env->eq(env, type, integer)) {
            intmax_t x = env->extract_integer(env, v);
            if (env->non_local_exit_check(env) == emacs_funcall_exit_signal) {
                env->non_local_exit_clear(env);
                return fail(q, "SQL integer out of range");
            }
            rc = sqlite3_bind_int64(s, i, x);
        } else if (env->eq(env, type, real)) {
            double x = env->extract_float(env, v);
            if (!isfinite(x)) return fail(q, "non-finite SQL parameter");
            rc = sqlite3_bind_double(s, i, x);
        } else if (env->eq(env, type, text)) {
            int size;
            char *p = string(q, v, &size);
            if (!p) return false;
            rc = sqlite3_bind_text(s, i, p, size, sqlite3_free);
        } else return fail(q, "expected a scalar SQL parameter");
        if (rc || pending(env)) return false;
    }
    return !pending(env);
}

static bool output_text(struct query *q, const char *text, size_t size, emacs_value *value)
{
    if (size > (size_t)q->remaining)
        return fail(q, "result exceeds 32768 bytes; aggregate or narrow the query");
    q->remaining -= (int)size;
    if (!utf8(text, size)) return fail(q, "invalid UTF-8 in SQL result");
    *value = q->env->make_string(q->env, text, size);
    return !pending(q->env);
}

static bool cell(struct query *q, sqlite3_stmt *s, int i, emacs_value *value)
{
    emacs_env *env = q->env;
    switch (sqlite3_column_type(s, i)) {
    case SQLITE_NULL: *value = q->nil; break;
    case SQLITE_INTEGER: *value = env->make_integer(env, sqlite3_column_int64(s, i)); break;
    case SQLITE_FLOAT: {
        double x = sqlite3_column_double(s, i);
        if (!isfinite(x)) return fail(q, "non-finite SQL result");
        *value = env->make_float(env, x);
        break;
    }
    case SQLITE_TEXT: {
        const char *p = (const char *)sqlite3_column_text(s, i);
        return p && output_text(q, p, sqlite3_column_bytes(s, i), value);
    }
    default: return fail(q, "raw BLOB result; select a measurement such as length(bytes)");
    }
    return !pending(env);
}

static bool collect(struct query *q, sqlite3_stmt *original, sqlite3_stmt *s, emacs_value *out)
{
    emacs_env *env = q->env;
    emacs_value vector = env->intern(env, "vector"), values[MAX_COLUMNS], rows[MAX_ROWS], result[2];
    int n = sqlite3_column_count(original), nr = 0, rc;
    if (n > MAX_COLUMNS) return fail(q, "too many SQL result columns");
    for (int i = 0; i < n; ++i) {
        const char *name = sqlite3_column_name(original, i);
        if (!name || !output_text(q, name, strlen(name), values+i)) return false;
    }
    result[0] = env->funcall(env, vector, n, values);
    if (pending(env)) return false;
    while ((rc = sqlite3_step(s)) == SQLITE_ROW) {
        if (nr == MAX_ROWS) return fail(q, "result exceeds 500 rows; aggregate or narrow the query");
        for (int i = 0; i < n; ++i) if (!cell(q, s, i, values+i)) return false;
        rows[nr++] = env->funcall(env, vector, n, values);
        if (pending(env)) return false;
    }
    if (rc != SQLITE_DONE || timeout(q)) return false;
    result[1] = env->funcall(env, vector, nr, rows);
    *out = env->funcall(env, vector, 2, result);
    return !pending(env);
}

static bool execute(struct query *q, emacs_value *args, emacs_value *out)
{
    emacs_env *env = q->env;
    char *sql = string(q, args[2], NULL);
    if (!sql) return false;
    sqlite3_stmt *original = NULL, *fast = NULL;
    bool ok = strlen(sql) > MAX_SQL ? fail(q, "SQL exceeds 32768 bytes") : prepare(q, sql, &original);
    sqlite3_free(sql);
    if (ok && q->compressed && q->payload_reads && env->is_not_nil(env, args[4]) &&
        q->payload_reads == env->extract_integer(env, args[5])) {
        char *rewrite = string(q, args[4], NULL);
        if (!rewrite) ok = false;
        else {
            bool decoder = q->allow_decoder;
            /* Shadowing or a different projection: keep the original query. */
            if (!prepare(q, rewrite, &fast) ||
                sqlite3_bind_parameter_count(fast) != sqlite3_bind_parameter_count(original) ||
                sqlite3_column_count(fast) != sqlite3_column_count(original)) {
                sqlite3_finalize(fast);
                fast = NULL;
                q->allow_decoder = decoder;
                q->error = NULL;
            }
            sqlite3_free(rewrite);
        }
    }
    sqlite3_stmt *s = fast ? fast : original;
    ok = ok && !pending(env) && bind_params(q, s, args[3]) && collect(q, original, s, out);
    sqlite3_finalize(fast);
    sqlite3_finalize(original);
    return ok;
}

emacs_value archive_query(emacs_env *env, ptrdiff_t argc, emacs_value *args, void *data)
{
    (void)argc;
    (void)data;
    struct query q = {.env = env, .nil = env->intern(env, "nil"), .remaining = MAX_OUTPUT};
    emacs_value result = q.nil;
    /* Both limits are process-wide.  Even in a one-shot batch worker,
     * preserve a stricter limit and restore both before returning to Lisp. */
    sqlite3_int64 hard = sqlite3_hard_heap_limit64(-1), soft = sqlite3_soft_heap_limit64(-1);
    if (soft >= 0 && (!hard || hard > MAX_HEAP)) sqlite3_hard_heap_limit64(MAX_HEAP);
    sqlite3_int64 limit = sqlite3_hard_heap_limit64(-1);
    bool ok = false;
    if (hard < 0 || soft < 0 || limit <= 0 || limit > MAX_HEAP)
        fail(&q, "SQLite could not enforce the query memory budget");
    else {
        char *file = string(&q, env->vec_get(env, args[0], 0), NULL);
        ok = file && open_reader(&q, file, args[0], args[1]) && execute(&q, args, &result);
        sqlite3_free(file);
    }
    char message[512];
    if (!ok) {
        const char *error = q.expired ? "SQL execution exceeded 10 seconds" : q.error;
        if (!error) error = q.db ? sqlite3_errmsg(q.db) : "cannot open Ende archive";
        /* NO_VTAB reports virtual tables as absent. */
        const char *hint = !strncmp(error, "no such table:", 14) ? " (virtual tables are not authorized)" : "";
        sqlite3_snprintf(sizeof message, message, "%s%s", error, hint);
    }
    sqlite3_close(q.db);
    while (q.names) {
        struct name *next = q.names->next;
        sqlite3_free(q.names);
        q.names = next;
    }
    sqlite3_hard_heap_limit64(hard);
    sqlite3_soft_heap_limit64(soft);
    if (!ok && !pending(env)) {
        const char *error = utf8(message, strlen(message)) ? message : "invalid UTF-8 in SQLite error";
        emacs_value values[] = { env->make_string(env, "%s", 2), env->make_string(env, error, strlen(error)) };
        env->funcall(env, env->intern(env, "user-error"), 2, values);
    }
    return result;
}
