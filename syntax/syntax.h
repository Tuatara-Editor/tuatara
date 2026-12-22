/* syntax/syntax.h --- The calls of syntax/syntax.c, for syntax/helper.c.
   Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

   Included by both, so that the compiler sees one declaration of each call
   on the side that defines it and the side that uses it. What each does is
   said where it is defined. */

#ifndef TUATARA_SYNTAX_H
#define TUATARA_SYNTAX_H

#include <stdbool.h>
#include <stdint.h>
#include <tree_sitter/api.h>

/* Reads the text: returns the octets from BYTE on and stores how many there
   are in *LENGTH, zero at the end of the text. */
typedef const char *(*tuatara_reader)(void *payload, uint32_t byte, uint32_t *length);

TSTree *tuatara_parse(TSParser *parser, const TSTree *old, tuatara_reader read, void *payload,
                      _Atomic int32_t *cancel, uint32_t limit, uint64_t budget);
void tuatara_edit(TSTree *tree, uint32_t start, uint32_t old_end, uint32_t new_end,
                  uint32_t start_row, uint32_t start_column, uint32_t old_end_row, uint32_t old_end_column,
                  uint32_t new_end_row, uint32_t new_end_column);
bool tuatara_tree_has_error(const TSTree *tree);
void tuatara_tree_delete_aside(TSTree *tree);
void tuatara_query(TSQueryCursor *cursor, const TSQuery *query, const TSTree *tree, uint32_t start, uint32_t end,
                   const TSQueryCursorOptions *options);
int32_t tuatara_next_match(TSQueryCursor *cursor, uint32_t *pattern, uint32_t *captures, uint32_t max);
int32_t tuatara_ancestry(const TSTree *tree, uint32_t start, uint32_t end, uint32_t *out, uint32_t max);
int32_t tuatara_select_node(const TSTree *tree, uint32_t start, uint32_t end, int32_t how, uint32_t *out);
int32_t tuatara_set_included_ranges(TSParser *parser, const uint32_t *ranges, uint32_t count);
int32_t tuatara_node_child_ranges(const TSTree *tree, uint32_t start, uint32_t end, uint32_t symbol,
                                  bool named, uint32_t from, uint32_t to, uint32_t *out, uint32_t max);
bool tuatara_memory_back(void);
int64_t tuatara_held(void);
int64_t tuatara_address_space_left(bool fresh);
int64_t tuatara_physical_memory(void);

#endif
