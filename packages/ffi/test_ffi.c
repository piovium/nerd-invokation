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

#include "gitcg/gitcg.h"

#include <assert.h>
#include <stdio.h>
#include <string.h>

int main(int argc, char **argv) {
  gitcg_init(argc > 0 ? argv[0] : "test_ffi");

  int handle = gitcg_game_new_sample(42);
  assert(handle > 0);

  /* Check initial summary JSON & protobuf State */
  char *json = NULL;
  assert(gitcg_game_summary_json(handle, &json) == 0);
  assert(json != NULL);
  assert(strstr(json, "\"phase\":\"initHands\"") != NULL);
  gitcg_free_bytes(json);

  uint8_t *st_bytes = NULL;
  size_t st_len = 0;
  assert(gitcg_game_state_proto(handle, 0, &st_bytes, &st_len) == 0);
  assert(st_bytes != NULL && st_len > 0);
  gitcg_free_bytes(st_bytes);

  /* Poll first RPC (should be Switch_hands for P0) */
  int done = 1, who = -1, winner = -1;
  uint8_t *req_bytes = NULL;
  size_t req_len = 0;
  assert(gitcg_game_poll_step(handle, &done, &who, &winner, &req_bytes,
                              &req_len) == 0);
  assert(done == 0);
  assert(who == 0);
  assert(req_bytes != NULL && req_len > 0);
  gitcg_free_bytes(req_bytes);

  /* Response.switch_hands (field 2 = wire tag 0x12, length 0 = 0x00) */
  const uint8_t switch_hands_empty[2] = {0x12, 0x00};
  assert(gitcg_game_step_proto(handle, switch_hands_empty,
                               sizeof(switch_hands_empty), &done, &who,
                               &winner, &req_bytes, &req_len) == 0);
  assert(done == 0);
  assert(who == 1);
  gitcg_free_bytes(req_bytes);

  /* P1 also keeps all hands -> next RPC should be Choose_active for P0 */
  assert(gitcg_game_step_proto(handle, switch_hands_empty,
                               sizeof(switch_hands_empty), &done, &who,
                               &winner, &req_bytes, &req_len) == 0);
  assert(done == 0);
  assert(who == 0);
  gitcg_free_bytes(req_bytes);

  char *json2 = NULL;
  assert(gitcg_game_summary_json(handle, &json2) == 0);
  assert(strstr(json2, "\"phase\":\"initActives\"") != NULL);
  gitcg_free_bytes(json2);

  gitcg_game_free(handle);
  printf("C FFI test passed!\n");
  return 0;
}
