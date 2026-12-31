/* Explicit archive connections for Emacs.  Copyright (C) 2026 Peter Samarin
 * SPDX-License-Identifier: AGPL-3.0-only */
#include <emacs-module.h>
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

int emacs_module_init(struct emacs_runtime *runtime)
{
    emacs_env *env = runtime->get_environment(runtime);
    emacs_value args[] = {
        env->intern(env, "ende-archive--sqlite-open"),
        env->make_function(env, 3, 3, open_db, "Open FILE with READONLY and optional WRITER functions.", NULL)
    };
    env->funcall(env, env->intern(env, "fset"), 2, args);
    return env->non_local_exit_check(env) != emacs_funcall_exit_return;
}
