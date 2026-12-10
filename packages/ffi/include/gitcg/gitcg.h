/* Copyright (C) 2026 Piovium Labs
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as
 * published by the Free Software Foundation, either version 3 of the
 * License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Affero General Public License for more details.
 *
 * You should have received a copy of the GNU Affero General Public License
 * along with this program.  If not, see <https://www.gnu.org/licenses/>. */

#ifndef GITCG_H
#define GITCG_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* Initialize the embedded OCaml runtime. Safe to call multiple times. */
void gitcg_init(const char *argv0);

/* Create a new sample PvP game with the given PRNG seed.
 * Returns a positive game handle on success, or <= 0 on failure. */
int gitcg_game_new_sample(int seed);

/* Free a game handle and associated OCaml session state. */
void gitcg_game_free(int handle);

/* Read the current pending step without advancing it (e.g. right after
 * gitcg_game_new_sample). Returns 0 on success, -1 on error. */
int gitcg_game_poll_step(int handle, int *out_done, int *out_who,
                         int *out_winner, uint8_t **out_req_ptr,
                         size_t *out_req_len);

/* Advance the game by delivering a serialized Protobuf Rpc.Response.
 * Allocates *out_req_ptr with malloc; caller must release it via
 * gitcg_free_bytes(). Returns 0 on success, -1 on error. */
int gitcg_game_step_proto(int handle, const uint8_t *resp_ptr, size_t resp_len,
                          int *out_done, int *out_who, int *out_winner,
                          uint8_t **out_req_ptr, size_t *out_req_len);

/* Serialize the viewer-exposed Protobuf State.State message.
 * Viewer must be 0 or 1. Caller releases *out_state_ptr via gitcg_free_bytes(). */
int gitcg_game_state_proto(int handle, int viewer, uint8_t **out_state_ptr,
                           size_t *out_state_len);

/* Return a heap-allocated NUL-terminated JSON summary string.
 * Caller releases *out_json via gitcg_free_bytes(). */
int gitcg_game_summary_json(int handle, char **out_json);

/* Free buffers returned by gitcg_game_* functions. */
void gitcg_free_bytes(void *ptr);

#ifdef __cplusplus
}
#endif

#endif /* GITCG_H */
