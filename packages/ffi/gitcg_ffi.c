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

#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <stdlib.h>
#include <string.h>

static int g_initialized = 0;

void gitcg_init(const char *argv0) {
  if (g_initialized) {
    return;
  }
  const char *fallback = argv0 ? argv0 : "gitcg";
  char *arg0 = (char *)fallback;
  char *argv[2] = {arg0, NULL};
  caml_startup(argv);
  g_initialized = 1;
}

static int unpack_step_tuple(value tup, int *out_done, int *out_who,
                             int *out_winner, uint8_t **out_req_ptr,
                             size_t *out_req_len) {
  CAMLparam1(tup);
  CAMLlocal1(bytes_val);
  if (out_done) {
    *out_done = Bool_val(Field(tup, 0));
  }
  if (out_who) {
    *out_who = Int_val(Field(tup, 1));
  }
  if (out_winner) {
    *out_winner = Int_val(Field(tup, 2));
  }
  bytes_val = Field(tup, 3);
  size_t len = (size_t)caml_string_length(bytes_val);
  if (out_req_len) {
    *out_req_len = len;
  }
  if (out_req_ptr) {
    if (len == 0) {
      *out_req_ptr = NULL;
    } else {
      uint8_t *buf = (uint8_t *)malloc(len);
      if (!buf) {
        CAMLreturnT(int, -1);
      }
      memcpy(buf, Bytes_val(bytes_val), len);
      *out_req_ptr = buf;
    }
  }
  CAMLreturnT(int, 0);
}

int gitcg_game_new_sample(int seed) {
  CAMLparam0();
  const value *fn = caml_named_value("gitcg_new_sample_game");
  if (!fn) {
    CAMLreturnT(int, -1);
  }
  value res = caml_callback_exn(*fn, Val_int(seed));
  if (Is_exception_result(res)) {
    CAMLreturnT(int, -1);
  }
  CAMLreturnT(int, Int_val(res));
}

void gitcg_game_free(int handle) {
  CAMLparam0();
  const value *fn = caml_named_value("gitcg_destroy_game");
  if (fn) {
    caml_callback_exn(*fn, Val_int(handle));
  }
  CAMLreturn0;
}

int gitcg_game_poll_step(int handle, int *out_done, int *out_who,
                         int *out_winner, uint8_t **out_req_ptr,
                         size_t *out_req_len) {
  CAMLparam0();
  CAMLlocal1(res);
  const value *fn = caml_named_value("gitcg_poll_step");
  if (!fn) {
    CAMLreturnT(int, -1);
  }
  res = caml_callback_exn(*fn, Val_int(handle));
  if (Is_exception_result(res)) {
    CAMLreturnT(int, -1);
  }
  CAMLreturnT(int, unpack_step_tuple(res, out_done, out_who, out_winner,
                                     out_req_ptr, out_req_len));
}

int gitcg_game_step_proto(int handle, const uint8_t *resp_ptr, size_t resp_len,
                          int *out_done, int *out_who, int *out_winner,
                          uint8_t **out_req_ptr, size_t *out_req_len) {
  CAMLparam0();
  CAMLlocal2(resp_val, res);
  const value *fn = caml_named_value("gitcg_step_proto");
  if (!fn) {
    CAMLreturnT(int, -1);
  }
  resp_val = caml_alloc_initialized_string((mlsize_t)resp_len,
                                           (const char *)resp_ptr);
  res = caml_callback2_exn(*fn, Val_int(handle), resp_val);
  if (Is_exception_result(res)) {
    CAMLreturnT(int, -1);
  }
  CAMLreturnT(int, unpack_step_tuple(res, out_done, out_who, out_winner,
                                     out_req_ptr, out_req_len));
}

int gitcg_game_state_proto(int handle, int viewer, uint8_t **out_state_ptr,
                           size_t *out_state_len) {
  CAMLparam0();
  CAMLlocal1(res);
  const value *fn = caml_named_value("gitcg_state_proto");
  if (!fn) {
    CAMLreturnT(int, -1);
  }
  res = caml_callback2_exn(*fn, Val_int(handle), Val_int(viewer));
  if (Is_exception_result(res)) {
    CAMLreturnT(int, -1);
  }
  size_t len = (size_t)caml_string_length(res);
  *out_state_len = len;
  uint8_t *buf = (uint8_t *)malloc(len > 0 ? len : 1);
  if (!buf) {
    CAMLreturnT(int, -1);
  }
  if (len > 0) {
    memcpy(buf, Bytes_val(res), len);
  }
  *out_state_ptr = buf;
  CAMLreturnT(int, 0);
}

int gitcg_game_summary_json(int handle, char **out_json) {
  CAMLparam0();
  CAMLlocal1(res);
  const value *fn = caml_named_value("gitcg_summary_json");
  if (!fn) {
    CAMLreturnT(int, -1);
  }
  res = caml_callback_exn(*fn, Val_int(handle));
  if (Is_exception_result(res)) {
    CAMLreturnT(int, -1);
  }
  size_t len = (size_t)caml_string_length(res);
  char *buf = (char *)malloc(len + 1);
  if (!buf) {
    CAMLreturnT(int, -1);
  }
  memcpy(buf, String_val(res), len);
  buf[len] = '\0';
  *out_json = buf;
  CAMLreturnT(int, 0);
}

void gitcg_free_bytes(void *ptr) { free(ptr); }
