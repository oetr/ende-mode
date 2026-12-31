/* Copyright (C) 2026 Peter Samarin
 * SPDX-License-Identifier: AGPL-3.0-only */
#ifndef ENDE_STORAGE_H
#define ENDE_STORAGE_H
#include <sqlite3.h>
#include <stdint.h>

struct store;
struct store *store_open(sqlite3 *db);
void store_close(struct store *s);
/* All puts and the final flush belong to a single immediate transaction. */
int store_put(struct store *s, const uint8_t *bytes, int n, char hash[65]);
int store_extend(struct store *s, const char base[64], int prefix,
                 const uint8_t *tail, int n, const char hash[64]);
int store_flush(struct store *s);
sqlite3_int64 store_written(const struct store *s);
int archive_reader(sqlite3 *db);
int archive_writer(sqlite3 *db);
#endif
