/* Explicit archive connections for Emacs.  Copyright (C) 2026 Peter Samarin
 * SPDX-License-Identifier: AGPL-3.0-only */
#include "ende-archive-query.h"
#include "ende-archive-storage.h"

int plugin_is_GPL_compatible;

/* Emacs exposes neither sqlite3* nor a function registration API.  Scope
 * the initializer to this thread and the duration of one sqlite-open. */
static _Thread_local int mode;

static int init(sqlite3 *db, char **error, const sqlite3_api_routines *api)
{
    (void)error;
    (void)api;
    if (!mode) return SQLITE_OK;
    int rc = archive_reader(db);
    if (!rc && mode == 2) rc = archive_writer(db);
    return rc;
}

static emacs_value open_db(emacs_env *env, ptrdiff_t argc, emacs_value *argv, void *data)
{
    (void)argc;
    (void)data;
    emacs_value open = env->intern(env, "sqlite-open");
    void (*hook)(void) = (void (*)(void))init;
    if (mode || sqlite3_auto_extension(hook) != SQLITE_OK) {
        emacs_value nil = env->intern(env, "nil");
        env->non_local_exit_signal(env, env->intern(env, "sqlite-error"), nil);
        return nil;
    }
    mode = env->is_not_nil(env, argv[2]) ? 2 : 1;
    emacs_value db = env->funcall(env, open, env->is_not_nil(env, argv[1]) ? 2 : 1, argv);
    mode = 0;
    sqlite3_cancel_auto_extension(hook);
    return db;
}

static int define(emacs_env *env, const char *name, int argc, emacs_function fn, const char *doc)
{
    emacs_value args[] = {
        env->intern(env, name), env->make_function(env, argc, argc, fn, doc, NULL)
    };
    env->funcall(env, env->intern(env, "fset"), 2, args);
    return env->non_local_exit_check(env) != emacs_funcall_exit_return;
}

int emacs_module_init(struct emacs_runtime *runtime)
{
    emacs_env *env = runtime->get_environment(runtime);
    return define(env, "ende-archive--sqlite-open", 3, open_db,
                  "Open FILE with READONLY and optional WRITER functions.") ||
           define(env, "ende-archive--query", 6, archive_query,
                  "Run SQL with PARAMS on MAIN and optional ANALYTICS in a batch worker.\n"
                  "FAST and COUNT describe an optional manifest-length rewrite.\n"
                  "Return a vector [COLUMNS ROWS] or signal a user error.");
}
