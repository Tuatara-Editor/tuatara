/* syntax/helper.c --- The program that parses for the editor, shut in.
   Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

   Built by tools/grammars.sh, with tree-sitter and syntax/syntax.c, into
   tuatara-syntax-helper beside the grammars. The editor starts it shut in
   (src/io/sandbox.lisp: no network, no files but the grammars, its memory
   held), one for each file it parses or one for the files of projects you
   trust, and asks it everything it knows of syntax trees over its standard
   input, a local socket both ways. So a grammar's own code, which a file's
   text sets going (a scanner), runs in this program and never in the
   editor: when it goes wrong, crashing, looping or taking memory without
   end, this program is ended and another started, and the editor carries
   on.

   The editor speaks to it over connections, local sockets: its standard
   input is the first, over which the editor hands it the others
   (OP_CONNECT, with the socket's descriptor), one for each of the editor's
   threads asking at once, each served by a thread of this program's own.
   What goes over a connection are messages: a header of three 32-bit numbers
   (the octets after it, the number of the request, what is asked or, in a
   reply, how it went), then what the message holds, numbers of 32 bits
   unless said. The editor asks; this program answers each request with a
   reply of the same number, on the same connection. The one thing it asks
   the editor is the text a parse reads (OP_READ), on the connection the
   parse was asked on, a request numbered with the top bit set. Trees,
   parsers and queries are known by numbers this program gives them, or for
   queries the editor gives. */

#define _GNU_SOURCE
#include <dlfcn.h>
#include <errno.h>
#include <malloc.h>
#include <pthread.h>
#include <signal.h>
#include <stdatomic.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/prctl.h>
#include <sys/resource.h>
#include <sys/socket.h>
#include <time.h>
#include <unistd.h>
#include <tree_sitter/api.h>

#include "syntax.h"

/* What is asked. */
enum {
  OP_GRAMMAR = 1,     /* name -> version, count, then per symbol: named (0/1), length, octets */
  OP_PARSER,          /* grammar name -> parser */
  OP_PARSER_DELETE,   /* parser -> */
  OP_PARSE,           /* parser, old tree or 0, limit ms, budget (64 bits), the parse's number (from 1)
                         -> tree or 0, why */
  OP_CANCEL,          /* parser, the number of the parse to stop, on the first connection -> (no reply) */
  OP_COPY = 7,        /* tree -> tree (6 is not used) */
  OP_TREE_DELETE,     /* tree -> (its nodes deleted after the reply) */
  OP_QUERY,           /* query, grammar name, source -> 0, captures, patterns, ... or 1, offset, kind */
  OP_QUERY_DELETE,    /* query -> */
  OP_DISABLE,         /* query, pattern -> */
  OP_MATCHES,         /* query, tree, start, end, most, ms, floor -> matches: pattern, count, count x (capture,
                         start, end, symbol), only those with a capture touching the octets start below end
                         (TOUCHES); more than most, far more left out (SCANNED), or not found in ms
                         milliseconds: TOO_MANY; some dropped by the cursor: PARTIAL, those found given */
  OP_ANCESTRY,        /* tree, start, end -> count x (start, end, symbol, flags, named children) */
  OP_SELECT,          /* tree, start, end, how -> found, start, end */
  OP_CHILDREN,        /* tree, start, end, symbol, named, from, to -> count or -1, count x (start, end) */
  OP_HAS_ERROR,       /* tree -> 0/1 */
  OP_RESET,           /* parser -> */
  OP_MEMORY,          /* -> held (64 bits), memory back (0/1), left (64 bits) */
  OP_CONNECT,         /* on the first connection, with a socket's descriptor -> (no reply) */
  OP_PARSE_RANGES,    /* texts in other languages: n, the milliseconds the matches of all may take, those
                         each one's may take, floor (SCANNED), then for each a tree already made, or 0 then
                         its grammar's name, count, count x six numbers, limit ms, budget (64 bits);
                         and the queries to run on the tree: n, n x (query, start, end, most); after them
                         the text: the octet it starts at, its length and its octets (no length:
                         asked for as a parse's is) -> for each, tree or 0, why, then for each query
                         its matches, after their octets (as OP_MATCHES gives them) */
  OP_MATCHES_MANY,    /* n, ms, floor, n x (query, tree, start, end, most) -> for each, its matches after their
                         octets, all found in ms milliseconds or each part not found TOO_MANY_LENGTH */
  OP_CHILDREN_MANY,   /* n, n x (tree, start, end, symbol, named, from, to) -> for each, as OP_CHILDREN gives */
  OP_EDITS,           /* tree, copy (0/1), n, n x (start, old end, new end, and the row and column of
                         each), in order -> with copy 1, a copy of the tree after them, else 0 */
  OP_VERSION,         /* never asked: what the first message says, PROTOCOL, written on the first connection
                         as this program starts, before anything is read */
  OP_READ = 64,       /* asked of the editor: parser, octet -> the octets */
};

/* How a request went, in its reply's third number: TOO_LARGE when the reply
   would pass REPLY_MOST, TOO_MANY when a part has more matches than asked
   for, PARTIAL when the matches given are not all there are, as more were
   under way at once than the cursor follows (MATCHES_UNDER_WAY). */
enum { DONE = 0, REFUSED = 1, TOO_LARGE = 2, TOO_MANY = 3, PARTIAL = 4 };

/* The number of what requests and replies hold, written as this program
   starts (OP_VERSION). It goes up by one with every change to an op's
   request or reply, and the editor's +HELPER-PROTOCOL+
   (src/syntax/helper.lisp) with it: the editor uses no helper that gives
   another. */
#define PROTOCOL 6

/* The octets given for a part's matches in place of them when there are
   more than the request allows (TOO_MANY). */
#define TOO_MANY_LENGTH 0xfffffffeu

/* Set in a part's octets, before its matches, when they are not all there
   are (PARTIAL); a reply's octets never reach it (REPLY_MOST). */
#define PARTIAL_LENGTH 0x80000000u

/* The most matches a query cursor follows at once, with a capture made:
   past it the one begun earliest is dropped, and the matches found are said
   to be PARTIAL. A nest of code a thousand deep, or a list as long under a
   pattern of siblings, comes near it. Each node costs time for every match
   under way: where they pile up, as in a list of 100,000 under such a
   pattern, the cursor takes seconds, cut short by the request's time. */
#define MATCHES_UNDER_WAY 1024

/* The most octets a reply may hold, as the editor takes them. */
#ifndef REPLY_MOST
#define REPLY_MOST (256u << 20)
#endif
_Static_assert(REPLY_MOST < PARTIAL_LENGTH, "a part's octets would reach PARTIAL_LENGTH");

#define TOP_BIT 0x80000000u

/* ---- a connection, read and written by its thread alone ---- */

/* BODY holds the body of the request being answered; TEXT the text a parse
   asked for on it, apart, so that the request stays whole while it runs. */
typedef struct {
  int fd;
  char *body;
  uint32_t room;
  char *text;
  uint32_t text_room;
} Connection;

static bool write_all(int fd, const void *data, size_t size) {
  const char *at = data;
  while (size > 0) {
    ssize_t n = write(fd, at, size);
    if (n < 0 && errno == EINTR) continue;
    if (n <= 0) return false;
    at += n;
    size -= (size_t)n;
  }
  return true;
}

static bool send_message(Connection *c, uint32_t id, uint32_t how, const void *body, uint32_t size) {
  uint32_t header[3] = {size, id, how};
  return write_all(c->fd, header, sizeof header) && (!size || write_all(c->fd, body, size));
}

static bool read_all(int fd, void *data, size_t size) {
  char *at = data;
  while (size > 0) {
    ssize_t n = read(fd, at, size);
    if (n < 0 && errno == EINTR) continue;
    if (n <= 0) return false;
    at += n;
    size -= (size_t)n;
  }
  return true;
}

/* The most octets a message's body may hold, as the editor sends them. */
#define BODY_MOST (256u << 20)

/* Read from FD the SIZE octets of a message's body, a zero after them, into
   *BODY, grown when its *ROOM is too little; false when there are too many
   or the connection has ended. */
static bool read_body(int fd, uint32_t size, char **body, uint32_t *room) {
  if (size > BODY_MOST) return false;
  if (size + 1 > *room) {
    char *grown = realloc(*body, size + 1);
    if (!grown) _exit(3);
    *body = grown;
    *room = size + 1;
  }
  if (!read_all(fd, *body, size)) return false;
  (*body)[size] = 0;
  return true;
}

/* Read the next message from FD: its header into HEADER, its body into
   *BODY, which has *ROOM octets; false when the connection has ended. */
static bool read_into(int fd, uint32_t header[3], char **body, uint32_t *room) {
  return read_all(fd, header, 12) && read_body(fd, header[0], body, room);
}

/* The next message of connection C: its header in HEADER, its body in
   C->body; false when the connection has ended. */
static bool read_message(Connection *c, uint32_t header[3]) {
  return read_into(c->fd, header, &c->body, &c->room);
}

/* A reply's body, made up as it is written; TOO_LARGE once more than
   REPLY_MOST was put in it, the rest then left out. */
typedef struct {
  char *data;
  uint32_t size, room;
  bool too_large;
} Out;

static void out_put(Out *out, const void *data, uint32_t size) {
  if (out->too_large || (uint64_t)out->size + size > REPLY_MOST) {
    out->too_large = true;
    return;
  }
  if (out->size + size > out->room) {
    uint64_t room = out->room ? out->room : 4096;
    while (room < (uint64_t)out->size + size) room *= 2;
    if (room > REPLY_MOST) room = REPLY_MOST;
    char *data = realloc(out->data, (size_t)room);
    if (!data) _exit(3);
    out->data = data;
    out->room = (uint32_t)room;
  }
  memcpy(out->data + out->size, data, size);
  out->size += size;
}

static void out_u32(Out *out, uint32_t value) { out_put(out, &value, 4); }

/* ---- what this program holds, by number ---- */

typedef struct {
  void **items;
  uint32_t count;
} Table;

static pthread_mutex_t table_lock = PTHREAD_MUTEX_INITIALIZER;

/* Under the table's lock: make TABLE hold at least COUNT places, those added
   empty. */
static void table_room(Table *table, uint32_t count) {
  if (count <= table->count) return;
  uint32_t grown = count * 2 + 16;
  void **items = realloc(table->items, sizeof(void *) * grown);
  if (!items) _exit(3);
  memset(items + table->count, 0, sizeof(void *) * (grown - table->count));
  table->items = items;
  table->count = grown;
}

/* Under the table's lock: the index of TABLE's first empty place, made when
   there is none. */
static uint32_t table_free_place(Table *table) {
  uint32_t i;
  for (i = 0; i < table->count && table->items[i]; i++) {}
  table_room(table, i + 1);
  return i;
}

/* Put ITEM in TABLE; its number, from 1. */
static uint32_t table_put(Table *table, void *item) {
  pthread_mutex_lock(&table_lock);
  uint32_t i = table_free_place(table);
  table->items[i] = item;
  pthread_mutex_unlock(&table_lock);
  return i + 1;
}

static void *table_take(Table *table, uint32_t number) {
  pthread_mutex_lock(&table_lock);
  void *item = NULL;
  if (number >= 1 && number <= table->count) {
    item = table->items[number - 1];
    table->items[number - 1] = NULL;
  }
  pthread_mutex_unlock(&table_lock);
  return item;
}

static Table parsers;

/* The trees and queries, which any connection may use while another lets
   go of them or changes them: each kept in a HELD, used while held (HOLD),
   changed only by the one holding it alone, and let go only once taken out
   of its table and held by none (LET_GO). Its number may be given to
   another as soon as it is taken out. */
typedef struct {
  void *item;
  uint32_t holds;
  bool taken;
  pthread_rwlock_t lock;
} Held;

typedef struct {
  Table places;
  void (*destroy)(void *item);
} Shared;

/* Under the table's lock: when HELD is taken out of its table and held by
   none, let go of HELD and give its item, for the caller to let go of once
   the lock is let go (FINISH); else NULL. */
static void *held_ended(Held *held) {
  if (!held->taken || held->holds != 0) return NULL;
  void *item = held->item;
  pthread_rwlock_destroy(&held->lock);
  free(held);
  return item;
}

/* Let go of ITEM of TABLE, if any, given by HELD_ENDED. */
static void finish(Shared *table, void *item) {
  if (item) table->destroy(item);
}

static Held *held_new(void *item) {
  Held *held = calloc(1, sizeof *held);
  if (!held) _exit(3);
  held->item = item;
  pthread_rwlock_init(&held->lock, NULL);
  return held;
}

/* Put ITEM in TABLE, its number from 1 in *NUMBER, held by the caller (HOLD,
   with others) before another connection can let it go. */
static Held *shared_put_held(Shared *table, void *item, uint32_t *number) {
  Held *held = held_new(item);
  held->holds = 1;
  pthread_rwlock_rdlock(&held->lock);
  pthread_mutex_lock(&table_lock);
  uint32_t i = table_free_place(&table->places);
  table->places.items[i] = held;
  pthread_mutex_unlock(&table_lock);
  *number = i + 1;
  return held;
}

/* Take HELD out of TABLE, when it still stands there: let go of now, or by the
   last that holds it. */
static void shared_take_held(Shared *table, Held *held) {
  void *ended = NULL;
  pthread_mutex_lock(&table_lock);
  for (uint32_t i = 0; i < table->places.count; i++)
    if (table->places.items[i] == held) {
      table->places.items[i] = NULL;
      held->taken = true;
      ended = held_ended(held);
      break;
    }
  pthread_mutex_unlock(&table_lock);
  finish(table, ended);
}

/* Put ITEM in TABLE; its number, from 1. */
static uint32_t shared_put(Shared *table, void *item) {
  uint32_t number;
  Held *held = shared_put_held(table, item, &number);
  pthread_rwlock_unlock(&held->lock);
  void *ended;
  pthread_mutex_lock(&table_lock);
  held->holds--;
  ended = held_ended(held);
  pthread_mutex_unlock(&table_lock);
  finish(table, ended);
  return number;
}

/* Take the item numbered NUMBER out of TABLE: let go of now, or by the last
   that holds it. */
static void shared_take(Shared *table, uint32_t number) {
  void *ended = NULL;
  pthread_mutex_lock(&table_lock);
  if (number >= 1 && number <= table->places.count && table->places.items[number - 1]) {
    Held *held = table->places.items[number - 1];
    table->places.items[number - 1] = NULL;
    held->taken = true;
    ended = held_ended(held);
  }
  pthread_mutex_unlock(&table_lock);
  finish(table, ended);
}

/* Put ITEM in TABLE as number NUMBER (from 1, at most 2^24), the item there
   before taken out. */
static void shared_set(Shared *table, uint32_t number, void *item) {
  Held *held = held_new(item);
  pthread_mutex_lock(&table_lock);
  table_room(&table->places, number);
  Held *before = table->places.items[number - 1];
  table->places.items[number - 1] = held;
  void *ended = NULL;
  if (before) {
    before->taken = true;
    ended = held_ended(before);
  }
  pthread_mutex_unlock(&table_lock);
  finish(table, ended);
}

/* The item numbered NUMBER of TABLE, held until LET_GO: with others to read
   it, or ALONE to change it, NULL when another holds it so or there is none. */
static Held *hold(Shared *table, uint32_t number, bool alone) {
  pthread_mutex_lock(&table_lock);
  Held *held = number >= 1 && number <= table->places.count ? table->places.items[number - 1] : NULL;
  if (held) held->holds++;
  pthread_mutex_unlock(&table_lock);
  if (!held) return NULL;
  if (alone ? pthread_rwlock_trywrlock(&held->lock) != 0 : pthread_rwlock_rdlock(&held->lock) != 0) {
    pthread_mutex_lock(&table_lock);
    held->holds--;
    void *ended = held_ended(held);
    pthread_mutex_unlock(&table_lock);
    finish(table, ended);
    return NULL;
  }
  return held;
}

/* Stop holding HELD, of TABLE (HOLD); NULL is nothing. */
static void let_go(Shared *table, Held *held) {
  if (!held) return;
  pthread_rwlock_unlock(&held->lock);
  pthread_mutex_lock(&table_lock);
  held->holds--;
  void *ended = held_ended(held);
  pthread_mutex_unlock(&table_lock);
  finish(table, ended);
}

/* A query, kept with the language it was made for: run only on trees of that language. */
typedef struct {
  TSQuery *query;
  const TSLanguage *language;
} Query;

/* Trees let go of, deleted in turn by a thread of their own (FREEING), so
   that a request letting go of a large tree is answered at once: deleting
   one takes a moment for each of its nodes. What they give back is not
   counted as room in the budget of a parse running meanwhile
   (tuatara_tree_delete_aside). */
typedef struct Freed {
  TSTree *tree;
  struct Freed *next;
} Freed;

static pthread_mutex_t freeing_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t freeing_wanted = PTHREAD_COND_INITIALIZER;
static Freed *freeing_queue;

/* Delete TREE by the thread that deletes trees; here when there is no memory
   to note it. */
static void tree_destroy(void *tree) {
  Freed *freed = malloc(sizeof *freed);
  if (!freed) {
    ts_tree_delete(tree);
    return;
  }
  freed->tree = tree;
  pthread_mutex_lock(&freeing_lock);
  freed->next = freeing_queue;
  freeing_queue = freed;
  pthread_cond_signal(&freeing_wanted);
  pthread_mutex_unlock(&freeing_lock);
}

/* What the thread that deletes trees does: wait for trees let go of
   (TREE_DESTROY) and delete them, for as long as this program runs. */
static void *freeing(void *unused) {
  (void)unused;
  for (;;) {
    pthread_mutex_lock(&freeing_lock);
    while (!freeing_queue) pthread_cond_wait(&freeing_wanted, &freeing_lock);
    Freed *freed = freeing_queue;
    freeing_queue = NULL;
    pthread_mutex_unlock(&freeing_lock);
    while (freed) {
      Freed *next = freed->next;
      tuatara_tree_delete_aside(freed->tree);
      free(freed);
      freed = next;
    }
  }
  return NULL;
}

static void query_destroy(void *item) {
  Query *q = item;
  ts_query_delete(q->query);
  free(q);
}

static Shared trees = {.destroy = tree_destroy}, queries = {.destroy = query_destroy};

/* ---- grammars ---- */

typedef struct Grammar {
  char name[65];
  const TSLanguage *language;
  struct Grammar *next;
} Grammar;

static Grammar *grammars;
/* The directories grammars are loaded from, in order: those the editor named. */
static char **grammar_directories;
static int grammar_directory_count;

/* The grammar NAME (letters, digits, _ and -), loaded from NAME.so in the
   first grammar directory that has it, the first time; NULL when there is
   none, or when that file cannot be loaded: a later directory's file of the
   same name is never taken in its place. */
static const TSLanguage *find_language(const char *name, uint32_t length) {
  if (length < 1 || length > 64) return NULL;
  for (uint32_t i = 0; i < length; i++) {
    char c = name[i];
    if (!((c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_' || c == '-')) return NULL;
  }
  for (Grammar *g = grammars; g; g = g->next)
    if (strlen(g->name) == length && memcmp(g->name, name, length) == 0) return g->language;
  char path[4200], symbol[80];
  snprintf(symbol, sizeof symbol, "tree_sitter_%.*s", (int)length, name);
  for (char *c = symbol; *c; c++) if (*c == '-') *c = '_';
  void *library = NULL;
  for (int i = 0; i < grammar_directory_count; i++) {
    snprintf(path, sizeof path, "%s/%.*s.so", grammar_directories[i], (int)length, name);
    if (access(path, F_OK) == 0) {
      library = dlopen(path, RTLD_NOW | RTLD_LOCAL);
      break;
    }
  }
  if (!library) return NULL;
  const TSLanguage *(*entry)(void) = (const TSLanguage *(*)(void))dlsym(library, symbol);
  const TSLanguage *language = entry ? entry() : NULL;
  if (!language || ts_language_abi_version(language) < 13 || ts_language_abi_version(language) > 15) return NULL;
  Grammar *g = calloc(1, sizeof *g);
  if (!g) _exit(3);
  memcpy(g->name, name, length);
  g->language = language;
  g->next = grammars;
  grammars = g;
  return language;
}

/* ---- parsers ---- */

typedef struct {
  TSParser *parser;
  uint32_t number;
  pthread_mutex_t lock;
  /* BUSY while a parse runs; ENDING when the parser is to be deleted once
     it is done; SPOILED once memory ran out within a parse, which left its
     tree-sitter parser half made, not to be used again nor deleted */
  bool busy, ending, spoiled;
  _Atomic int32_t cancel;
  /* the number of its latest parse, and of the one last asked to stop, which
     may be asked before that parse has begun or after it has ended; under
     the table's lock */
  uint32_t parse, stopped;
  /* the connection the parse was asked on, which its text is read over;
     or the text it was given with the request, GIVEN octets of it from
     octet GIVEN_FROM, at GIVEN_TEXT */
  Connection *connection;
  const char *given_text;
  uint32_t given_from, given;
} Parser;

static void parser_delete(Parser *p) {
  table_take(&parsers, p->number);
  if (!p->spoiled) ts_parser_delete(p->parser);
  free(p);
}

/* The parser NUMBER, made busy for the caller alone, or NULL when there is
   none, another uses it, it is spoiled or it is being deleted. Looked up and claimed
   under the table's lock, which deleting it takes first, so that it is not
   freed meanwhile. */
static Parser *parser_claim(uint32_t number) {
  pthread_mutex_lock(&table_lock);
  Parser *p = number >= 1 && number <= parsers.count ? parsers.items[number - 1] : NULL;
  if (p) {
    pthread_mutex_lock(&p->lock);
    bool free_to_use = !p->busy && !p->ending && !p->spoiled;
    if (free_to_use) p->busy = true;
    pthread_mutex_unlock(&p->lock);
    if (!free_to_use) p = NULL;
  }
  pthread_mutex_unlock(&table_lock);
  return p;
}

/* Let go of P, claimed by PARSER_CLAIM, deleting it when that was asked meanwhile. */
static void parser_release(Parser *p) {
  pthread_mutex_lock(&p->lock);
  p->busy = false;
  bool ending = p->ending;
  pthread_mutex_unlock(&p->lock);
  if (ending) parser_delete(p);
}

/* Begin parse NUMBER of P, claimed by PARSER_CLAIM: stopped at once when that was asked already. */
static void parse_begin(Parser *p, uint32_t number) {
  pthread_mutex_lock(&table_lock);
  p->parse = number;
  p->cancel = number != 0 && p->stopped == number;
  pthread_mutex_unlock(&table_lock);
}

/* Stop parse NUMBER of the parser PARSER, under way or not begun yet; no other parse of it. */
static void parse_stop(uint32_t parser, uint32_t number) {
  /* under the table's lock, which deleting the parser takes first */
  pthread_mutex_lock(&table_lock);
  Parser *p = parser >= 1 && parser <= parsers.count ? parsers.items[parser - 1] : NULL;
  if (p) {
    p->stopped = number;
    /* a parse stopped for a reason of its own keeps that one */
    int32_t none = 0;
    if (p->parse == number) atomic_compare_exchange_strong(&p->cancel, &none, 1);
  }
  pthread_mutex_unlock(&table_lock);
}

/* The text from octet BYTE on of the text the parse of PARSER reads, asked
   of the editor on the parse's connection; a zero LENGTH at its end, and
   when the connection has ended. */
static const char *read_text(void *payload, uint32_t byte, uint32_t *length) {
  Parser *p = payload;
  Connection *c = p->connection;
  if (p->given_text) {
    *length = byte >= p->given_from && byte - p->given_from < p->given ? p->given - (byte - p->given_from) : 0;
    return *length ? p->given_text + (byte - p->given_from) : "";
  }
  uint32_t body[2] = {p->number, byte}, header[3];
  *length = 0;
  if (!send_message(c, TOP_BIT | p->number, OP_READ, body, sizeof body)) return "";
  if (!read_into(c->fd, header, &c->text, &c->text_room) || header[1] != (TOP_BIT | p->number)) {
    p->cancel = 1;
    return "";
  }
  *length = header[0];
  return header[0] ? c->text : "";
}

/* ---- the requests ---- */

static uint32_t word(const char *body, uint32_t size, uint32_t i) {
  uint32_t value = 0;
  if ((i + 1) * 4 <= size) memcpy(&value, body + 4 * i, 4);
  return value;
}

/* A parser a connection keeps for each grammar it parses ranges of text in
   (text in another language), used again. */
typedef struct Kept {
  const TSLanguage *language;
  Parser *parser;
  struct Kept *next;
} Kept;

/* What a connection's thread answers with: the reply made up, the numbers
   a call into tree-sitter gives, the cursor queries run with, the parsers
   kept for ranges of text. */
typedef struct {
  Out out;
  uint32_t numbers[4 * 1024 * 5];
  TSQueryCursor *cursor;
  Kept *kept;
} Answering;

static pthread_mutex_t grammar_lock = PTHREAD_MUTEX_INITIALIZER;

/* Now on the monotonic clock, in nanoseconds. */
static uint64_t now_ns(void) {
  struct timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  return (uint64_t)now.tv_sec * 1000000000u + (uint64_t)now.tv_nsec;
}

/* When the matches of a request must be found by: DEADLINE, on the clock of
   NOW_NS; OVER once it passed, and a cursor was stopped. */
typedef struct {
  uint64_t deadline;
  bool over;
} Deadline;

/* MS milliseconds from now, as a Deadline. */
static Deadline deadline_in(uint32_t ms) {
  return (Deadline){now_ns() + (uint64_t)ms * 1000000u, false};
}

/* The cursor's check, after each hundred of its operations, against its
   DEADLINE (TSQueryCursorState's payload): true, to stop it, once that
   passed. A cursor step may take time with the depth of the tree, so its
   work is held by time, not counted. */
static bool deadline_passed(TSQueryCursorState *state) {
  Deadline *deadline = state->payload;
  if (!deadline->over && now_ns() > deadline->deadline) deadline->over = true;
  return deadline->over;
}

/* True when the octets FROM below TO touch the part START below END: they
   share an octet, or, when either holds none, one lies within the other or
   at its edge. */
static bool touches(uint32_t from, uint32_t to, uint32_t start, uint32_t end) {
  if (from == to || start == end) return from <= end && to >= start;
  return from < end && to > start;
}

/* Put in OUT the matches of QUERY in TREE from START below END with a
   capture touching that part (TOUCHES), as OP_MATCHES gives them, after
   their octets when SIZED (all ones when the query or the tree is not
   known). More than MOST of them, more given by the cursor than SCANNED
   (four times MOST, or FLOOR when that is more), those left out counted, or
   not all found by DEADLINE: none put (after SIZED, TOO_MANY_LENGTH in place
   of their octets), and TOO_MANY. Matches the cursor dropped, as more were
   under way than it follows: those found put (after SIZED, PARTIAL_LENGTH
   set in their octets), and PARTIAL. Else DONE. The editor gives a FLOOR of
   millions, its time holding what they cost. */
static uint32_t put_matches(Out *out, Answering *a, Query *q, TSTree *tree, uint32_t start, uint32_t end, uint32_t most,
                             uint32_t floor, Deadline *deadline, bool sized) {
  /* nothing more once the reply is too large: it is refused whole */
  if (out->too_large) return DONE;
  uint32_t at = out->size;
  if (sized) out_u32(out, 0);
  if (out->too_large) return DONE;
  /* rules of another language, or a part of the text ending before it starts: no matches */
  if (!q || !tree || ts_tree_language(tree) != q->language || start > end) {
    if (sized) memcpy(out->data + at, &(uint32_t){0xffffffffu}, 4);
    return DONE;
  }
  uint32_t pattern, kept = 0;
  uint64_t scanned = 0, scanned_most = (uint64_t)most * 4;
  if (scanned_most < floor) scanned_most = floor;
  /* the cursor holds OPTIONS while it runs, here alone */
  TSQueryCursorOptions options = {deadline, deadline_passed};
  tuatara_query(a->cursor, q->query, tree, start, end, &options);
  int32_t count;
  bool too_many = false;
  while (!out->too_large && (count = tuatara_next_match(a->cursor, &pattern, a->numbers, 64)) >= 0) {
    uint32_t n = count < 64 ? (uint32_t)count : 64;
    /* a match whose nodes touch the part only where nothing is captured: left out */
    bool kept_match = false;
    for (uint32_t i = 0; i < n && !kept_match; i++)
      kept_match = touches(a->numbers[4 * i + 1], a->numbers[4 * i + 2], start, end);
    if (++scanned > scanned_most || (kept_match && kept == most)) {
      too_many = true;
      break;
    }
    /* the cursor's own checks may all fall on matches, which skip them */
    if ((scanned & 255) == 0 && now_ns() > deadline->deadline) {
      deadline->over = true;
      break;
    }
    if (!kept_match) continue;
    kept++;
    out_u32(out, pattern);
    out_u32(out, n);
    out_put(out, a->numbers, n * 16);
  }
  if (too_many || deadline->over) {
    if (out->too_large) return DONE;
    out->size = sized ? at + 4 : at;
    if (sized) memcpy(out->data + at, &(uint32_t){TOO_MANY_LENGTH}, 4);
    return TOO_MANY;
  }
  bool partial = ts_query_cursor_did_exceed_match_limit(a->cursor);
  if (sized && !out->too_large) {
    uint32_t size = (out->size - at - 4) | (partial ? PARTIAL_LENGTH : 0);
    memcpy(out->data + at, &size, 4);
  }
  return partial ? PARTIAL : DONE;
}

/* Answer on connection C request ID, asking HOW with BODY of SIZE octets
   (C->body), working in A; false when the connection has ended. */
static bool answer(Connection *c, Answering *a, uint32_t id, uint32_t how, char *body, uint32_t size) {
  Out out = a->out;
  uint32_t *numbers = a->numbers;
  out.size = 0;
  out.too_large = false;
  uint32_t status = DONE;
#define W(i) word(body, size, i)
  switch (how) {
  case OP_GRAMMAR: {
    pthread_mutex_lock(&grammar_lock);
    const TSLanguage *language = find_language(body, size);
    pthread_mutex_unlock(&grammar_lock);
    if (!language) { status = REFUSED; break; }
    uint32_t count = ts_language_symbol_count(language);
    out_u32(&out, ts_language_abi_version(language));
    out_u32(&out, count);
    for (uint32_t i = 0; i < count; i++) {
      const char *name = ts_language_symbol_name(language, (TSSymbol)i);
      uint32_t length = name ? (uint32_t)strlen(name) : 0;
      out_u32(&out, ts_language_symbol_type(language, (TSSymbol)i) == TSSymbolTypeRegular);
      out_u32(&out, length);
      out_put(&out, name ? name : "", length);
      while (out.size % 4) out_put(&out, "", 1);
    }
    break;
  }
  case OP_PARSER: {
    pthread_mutex_lock(&grammar_lock);
    const TSLanguage *language = find_language(body, size);
    pthread_mutex_unlock(&grammar_lock);
    TSParser *parser = language ? ts_parser_new() : NULL;
    if (!parser || !ts_parser_set_language(parser, language)) {
      if (parser) ts_parser_delete(parser);
      status = REFUSED;
      break;
    }
    Parser *p = calloc(1, sizeof *p);
    if (!p) _exit(3);
    p->parser = parser;
    pthread_mutex_init(&p->lock, NULL);
    p->number = table_put(&parsers, p);
    out_u32(&out, p->number);
    break;
  }
  case OP_PARSER_DELETE: {
    /* one parsing is deleted by its parse's thread once that is done */
    pthread_mutex_lock(&table_lock);
    Parser *p = W(0) >= 1 && W(0) <= parsers.count ? parsers.items[W(0) - 1] : NULL;
    bool now = false;
    if (p) {
      pthread_mutex_lock(&p->lock);
      now = !p->busy && !p->ending;
      if (now) p->busy = true;
      p->ending = true;
      pthread_mutex_unlock(&p->lock);
    }
    pthread_mutex_unlock(&table_lock);
    if (now) parser_delete(p);
    break;
  }
  case OP_PARSE: {
    /* parsed here, the text read over this connection */
    if (size < 24) { status = REFUSED; break; }
    Parser *p = parser_claim(W(0));
    if (!p) { status = REFUSED; break; }
    Held *old_held = W(1) ? hold(&trees, W(1), false) : NULL;
    TSTree *old = old_held ? old_held->item : NULL;
    /* a tree of another language is no tree to begin from */
    if (old && ts_tree_language(old) != ts_parser_language(p->parser)) {
      let_go(&trees, old_held);
      parser_release(p);
      status = REFUSED;
      break;
    }
    uint32_t limit = W(2);
    uint64_t budget;
    memcpy(&budget, body + 12, 8);
    parse_begin(p, W(5));
    p->connection = c;
    /* the budget is held to half of what this program may still take, the
       figure kept read again when it is what holds the parse down: memory
       may have been given back since; a parse that spends a budget so held
       down is stopped as one that memory ran short for */
    bool tight = false;
    int64_t left = tuatara_address_space_left(false);
    if (left >= 0 && (budget == 0 || (uint64_t)(left / 2) < budget)) left = tuatara_address_space_left(true);
    if (left >= 0 && (budget == 0 || (uint64_t)(left / 2) < budget)) {
      budget = left / 2 > 0 ? (uint64_t)(left / 2) : 1;
      tight = true;
    }
    TSTree *tree = tuatara_parse(p->parser, old, read_text, p, &p->cancel, limit, budget);
    let_go(&trees, old_held);
    if (!tree && tight && p->cancel == 3) p->cancel = 6;
    out_u32(&out, tree ? shared_put(&trees, tree) : 0);
    out_u32(&out, (uint32_t)p->cancel);
    /* a parser left half way when memory ran out is not used again */
    if (!tree && p->cancel == 7) p->spoiled = true;
    else if (!tree) ts_parser_reset(p->parser);
    parser_release(p);
    break;
  }
  case OP_PARSE_RANGES: {
    /* first where each text's part of the request starts, and where the text given starts */
    uint32_t n = W(0), at = 16;
    uint32_t starts[256], asks[256], made_count = 0;
    Held *made[256];
    if (n > 256) { status = REFUSED; break; }
    bool good = true;
    for (uint32_t i = 0; i < n && good; i++) {
      starts[i] = at;
      if (at + 4 > size) { good = false; break; }
      if (word(body, size, at / 4) == 0) {
        uint32_t name_length = word(body, size, at / 4 + 1);
        if (name_length > 256) { good = false; break; }
        at += 8 + ((name_length + 3) & ~3u);
        uint32_t count = at + 4 <= size ? word(body, size, at / 4) : 0;
        if (count > 4096) { good = false; break; }
        at += 4 + count * 24 + 12;
      } else {
        at += 4;
      }
      asks[i] = at;
      uint32_t asked = at + 4 <= size ? word(body, size, at / 4) : 0;
      if (asked > 64) { good = false; break; }
      at += 4 + asked * 16;
      if (at > size) good = false;
    }
    if (!good || at + 8 > size) { status = REFUSED; break; }
    uint32_t given_from = word(body, size, at / 4), given = word(body, size, at / 4 + 1);
    /* the time left for the matches of all the texts, in nanoseconds */
    uint64_t left = (uint64_t)W(1) * 1000000u;
    const char *given_text = given > 0 && given <= size - at - 8 ? body + at + 8 : NULL;
    for (uint32_t i = 0; i < n && !out.too_large; i++) {
      uint32_t item = starts[i];
      TSTree *tree = NULL;
      Held *given_tree = NULL;
      uint32_t why = 0;
      /* the queries asked to run on it, held first (queries before trees, always) */
      uint32_t asked = word(body, size, asks[i] / 4);
      Held *asked_queries[64];
      for (uint32_t j = 0; j < asked; j++)
        asked_queries[j] = hold(&queries, word(body, size, asks[i] / 4 + 1 + 4 * j), false);
      if (word(body, size, item / 4) != 0) {
        given_tree = hold(&trees, word(body, size, item / 4), false);
        tree = given_tree ? given_tree->item : NULL;
        out_u32(&out, tree ? word(body, size, item / 4) : 0);
        item += 4;
      } else {
        /* parsed with a parser kept for its grammar */
        uint32_t name_length = word(body, size, item / 4 + 1);
        pthread_mutex_lock(&grammar_lock);
        const TSLanguage *language = find_language(body + item + 8, name_length);
        pthread_mutex_unlock(&grammar_lock);
        item += 8 + ((name_length + 3) & ~3u);
        uint32_t count = word(body, size, item / 4);
        const uint32_t *ranges = (const uint32_t *)(body + item + 4);
        item += 4 + count * 24;
        uint32_t limit = word(body, size, item / 4);
        uint64_t budget;
        memcpy(&budget, body + item + 4, 8);
        item += 12;
        Kept *k = a->kept;
        while (language && k && k->language != language) k = k->next;
        if (language && !k) {
          TSParser *parser = ts_parser_new();
          if (ts_parser_set_language(parser, language)) {
            k = calloc(1, sizeof *k);
            Parser *p = k ? calloc(1, sizeof *p) : NULL;
            if (!p) _exit(3);
            p->parser = parser;
            pthread_mutex_init(&p->lock, NULL);
            k->language = language;
            k->parser = p;
            k->next = a->kept;
            a->kept = k;
          } else {
            ts_parser_delete(parser);
          }
        }
        Parser *p = k ? k->parser : NULL;
        if (p && tuatara_set_included_ranges(p->parser, ranges, count)) {
          p->cancel = 0;
          p->connection = c;
          p->given_text = given_text;
          p->given_from = given_from;
          p->given = given_text ? given : 0;
          tree = tuatara_parse(p->parser, NULL, read_text, p, &p->cancel, limit, budget);
          p->given_text = NULL;
          why = (uint32_t)p->cancel;
          if (!tree && p->cancel == 7) {
            /* left half way: another is made next time */
            k->language = NULL;
          } else if (!tree) {
            ts_parser_reset(p->parser);
          }
        }
        /* held to the end of the request: another connection may let it go at once */
        uint32_t number = 0;
        if (tree) made[made_count++] = shared_put_held(&trees, tree, &number);
        out_u32(&out, number);
      }
      out_u32(&out, why);
      /* each text's matches their own time, from when they are looked for, within what is left of
         the time of all: the parses not counted */
      uint64_t started = now_ns(), own = (uint64_t)W(2) * 1000000u;
      Deadline deadline = {started + (own < left ? own : left), false};
      for (uint32_t j = 0; j < asked; j++) {
        put_matches(&out, a, tree && asked_queries[j] ? asked_queries[j]->item : NULL, tree,
                    word(body, size, item / 4 + 2 + 4 * j), word(body, size, item / 4 + 3 + 4 * j),
                    word(body, size, item / 4 + 4 + 4 * j), W(3), &deadline, true);
        let_go(&queries, asked_queries[j]);
      }
      uint64_t spent = now_ns() - started;
      left -= spent < left ? spent : left;
      let_go(&trees, given_tree);
    }
    /* a reply refused as too large: the trees it would have named let go */
    for (uint32_t i = 0; i < made_count; i++) {
      if (out.too_large) shared_take_held(&trees, made[i]);
      let_go(&trees, made[i]);
    }
    break;
  }
  case OP_EDITS: {
    uint32_t n = W(2);
    if (size < 12 || n > (size - 12) / 36) { status = REFUSED; break; }
    /* each edit ends where it starts or after, in octets and in rows and columns, and no
       row or column is past the octet it is of: else none is made */
    bool good = true;
    for (uint32_t i = 0; i < n && good; i++) {
      uint32_t at = 3 + 9 * i;
      uint32_t start_row = W(at + 3), start_column = W(at + 4);
      good = W(at) <= W(at + 1) && W(at) <= W(at + 2)
             && (start_row < W(at + 5) || (start_row == W(at + 5) && start_column <= W(at + 6)))
             && (start_row < W(at + 7) || (start_row == W(at + 7) && start_column <= W(at + 8)));
      for (uint32_t k = 0; k < 3 && good; k++)
        good = W(at + 3 + 2 * k) <= W(at + k) && W(at + 4 + 2 * k) <= W(at + k);
    }
    /* changed alone: refused while another uses it */
    Held *held = good ? hold(&trees, W(0), true) : NULL;
    if (!held) { status = REFUSED; break; }
    for (uint32_t i = 0; i < n; i++) {
      uint32_t at = 3 + 9 * i;
      tuatara_edit(held->item, W(at), W(at + 1), W(at + 2), W(at + 3), W(at + 4), W(at + 5), W(at + 6), W(at + 7),
                   W(at + 8));
    }
    out_u32(&out, W(1) ? shared_put(&trees, ts_tree_copy(held->item)) : 0);
    let_go(&trees, held);
    break;
  }
  case OP_COPY: {
    Held *held = hold(&trees, W(0), false);
    if (!held) { status = REFUSED; break; }
    out_u32(&out, shared_put(&trees, ts_tree_copy(held->item)));
    let_go(&trees, held);
    break;
  }
  case OP_TREE_DELETE: {
    shared_take(&trees, W(0));
    break;
  }
  case OP_QUERY: {
    uint32_t number = W(0), name_length = W(1);
    if (number < 1 || number > (1u << 24) || 8 + name_length > size) { status = REFUSED; break; }
    pthread_mutex_lock(&grammar_lock);
    const TSLanguage *language = find_language(body + 8, name_length);
    pthread_mutex_unlock(&grammar_lock);
    if (!language) { status = REFUSED; break; }
    uint32_t start = 8 + ((name_length + 3) & ~3u), offset = 0;
    TSQueryError kind = TSQueryErrorNone;
    TSQuery *query = start <= size ? ts_query_new(language, body + start, size - start, &offset, &kind) : NULL;
    if (!query) { out_u32(&out, 1); out_u32(&out, offset); out_u32(&out, kind); break; }
    uint32_t captures = ts_query_capture_count(query), patterns = ts_query_pattern_count(query);
    out_u32(&out, 0);
    out_u32(&out, captures);
    for (uint32_t i = 0; i < captures; i++) {
      uint32_t length;
      const char *name = ts_query_capture_name_for_id(query, i, &length);
      out_u32(&out, length);
      out_put(&out, name, length);
      while (out.size % 4) out_put(&out, "", 1);
    }
    out_u32(&out, patterns);
    for (uint32_t i = 0; i < patterns; i++) {
      uint32_t steps;
      const TSQueryPredicateStep *step = ts_query_predicates_for_pattern(query, i, &steps);
      out_u32(&out, ts_query_start_byte_for_pattern(query, i));
      out_u32(&out, ts_query_is_pattern_non_local(query, i));
      out_u32(&out, steps);
      for (uint32_t s = 0; s < steps; s++) {
        out_u32(&out, step[s].type);
        if (step[s].type == TSQueryPredicateStepTypeString) {
          uint32_t length;
          const char *text = ts_query_string_value_for_id(query, step[s].value_id, &length);
          out_u32(&out, length);
          out_put(&out, text, length);
          while (out.size % 4) out_put(&out, "", 1);
        } else {
          out_u32(&out, step[s].value_id);
        }
      }
    }
    /* the reply made whole first: kept from now on, another connection may let it go */
    if (out.too_large) {
      ts_query_delete(query);
      break;
    }
    Query *q = malloc(sizeof *q);
    if (!q) _exit(3);
    q->query = query;
    q->language = language;
    shared_set(&queries, number, q);
    break;
  }
  case OP_QUERY_DELETE: {
    shared_take(&queries, W(0));
    break;
  }
  case OP_DISABLE: {
    /* changed alone: refused while another uses it */
    Held *held = hold(&queries, W(0), true);
    if (!held) { status = REFUSED; break; }
    Query *q = held->item;
    if (W(1) < ts_query_pattern_count(q->query)) ts_query_disable_pattern(q->query, W(1));
    let_go(&queries, held);
    break;
  }
  case OP_MATCHES: {
    Held *q = hold(&queries, W(0), false);
    Held *tree = hold(&trees, W(1), false);
    if (!q || !tree) status = REFUSED;
    else {
      Deadline deadline = deadline_in(W(5));
      status = put_matches(&out, a, q->item, tree->item, W(2), W(3), W(4), W(6), &deadline, false);
    }
    let_go(&trees, tree);
    let_go(&queries, q);
    break;
  }
  case OP_MATCHES_MANY: {
    uint32_t n = W(0);
    if (n > 64 || size < 12 + n * 20) { status = REFUSED; break; }
    Deadline deadline = deadline_in(W(1));
    for (uint32_t i = 0; i < n; i++) {
      Held *q = hold(&queries, W(3 + 5 * i), false);
      Held *tree = hold(&trees, W(4 + 5 * i), false);
      put_matches(&out, a, q ? q->item : NULL, tree ? tree->item : NULL, W(5 + 5 * i), W(6 + 5 * i), W(7 + 5 * i),
                  W(2), &deadline, true);
      let_go(&trees, tree);
      let_go(&queries, q);
    }
    break;
  }
  case OP_ANCESTRY: {
    Held *tree = hold(&trees, W(0), false);
    if (!tree) { status = REFUSED; break; }
    int32_t n = tuatara_ancestry(tree->item, W(1), W(2), numbers, 1024);
    let_go(&trees, tree);
    out_put(&out, numbers, (uint32_t)n * 20);
    break;
  }
  case OP_SELECT: {
    Held *tree = hold(&trees, W(0), false);
    if (!tree) { status = REFUSED; break; }
    uint32_t found = (uint32_t)tuatara_select_node(tree->item, W(1), W(2), (int32_t)W(3), numbers);
    let_go(&trees, tree);
    out_u32(&out, found);
    out_put(&out, numbers, 8);
    break;
  }
  case OP_CHILDREN: {
    Held *tree = hold(&trees, W(0), false);
    if (!tree) { status = REFUSED; break; }
    int32_t n = tuatara_node_child_ranges(tree->item, W(1), W(2), W(3), W(4) != 0, W(5), W(6), numbers, 4096);
    let_go(&trees, tree);
    out_u32(&out, (uint32_t)n);
    if (n > 0) out_put(&out, numbers, (uint32_t)n * 8);
    break;
  }
  case OP_CHILDREN_MANY: {
    uint32_t n = W(0);
    if (n > 4096 || size < 4 + n * 28) { status = REFUSED; break; }
    for (uint32_t i = 0; i < n && !out.too_large; i++) {
      uint32_t k = 1 + 7 * i;
      Held *tree = hold(&trees, W(k), false);
      int32_t got = tree ? tuatara_node_child_ranges(tree->item, W(k + 1), W(k + 2), W(k + 3), W(k + 4) != 0,
                                                     W(k + 5), W(k + 6), numbers, 4096)
                         : -1;
      let_go(&trees, tree);
      out_u32(&out, (uint32_t)got);
      if (got > 0) out_put(&out, numbers, (uint32_t)got * 8);
    }
    break;
  }
  case OP_HAS_ERROR: {
    Held *tree = hold(&trees, W(0), false);
    if (!tree) { status = REFUSED; break; }
    out_u32(&out, tuatara_tree_has_error(tree->item));
    let_go(&trees, tree);
    break;
  }
  case OP_RESET: {
    /* not while it parses on another connection */
    Parser *p = parser_claim(W(0));
    if (!p) { status = REFUSED; break; }
    ts_parser_reset(p->parser);
    parser_release(p);
    break;
  }
  case OP_MEMORY: {
    int64_t held = tuatara_held(), left = tuatara_address_space_left(true);
    out_put(&out, &held, 8);
    out_u32(&out, tuatara_memory_back());
    out_u32(&out, 0);
    out_put(&out, &left, 8);
    break;
  }
  default:
    status = REFUSED;
  }
#undef W
  a->out = out;
  if (out.too_large) return send_message(c, id, TOO_LARGE, NULL, 0);
  return send_message(c, id, status, out.data, out.size);
}

/* What the thread of a connection does: answer its requests until it ends. */
static void *serve(void *payload) {
  Connection *c = payload;
  Answering *a = calloc(1, sizeof *a);
  if (!a) _exit(3);
  a->cursor = ts_query_cursor_new();
  ts_query_cursor_set_match_limit(a->cursor, MATCHES_UNDER_WAY);
  uint32_t header[3];
  while (read_message(c, header) && answer(c, a, header[1], header[2], c->body, header[0])) {}
  close(c->fd);
  ts_query_cursor_delete(a->cursor);
  for (Kept *k = a->kept, *next; k; k = next) {
    next = k->next;
    if (k->language) { ts_parser_delete(k->parser->parser); free(k->parser); }
    free(k);
  }
  free(a->out.data);
  free(a);
  free(c->body);
  free(c->text);
  free(c);
  return NULL;
}

/* Read the next message of the first connection, a socket descriptor sent
   with it put in *FD (-1 when none came); false when it has ended. */
static bool read_first(Connection *c, uint32_t header[3], int *fd) {
  *fd = -1;
  char control[CMSG_SPACE(sizeof(int))];
  struct iovec part = {header, 12};
  struct msghdr message = {0};
  message.msg_iov = &part;
  message.msg_iovlen = 1;
  message.msg_control = control;
  message.msg_controllen = sizeof control;
  ssize_t n;
  do n = recvmsg(c->fd, &message, MSG_CMSG_CLOEXEC); while (n < 0 && errno == EINTR);
  if (n <= 0) return false;
  for (struct cmsghdr *m = CMSG_FIRSTHDR(&message); m; m = CMSG_NXTHDR(&message, m))
    if (m->cmsg_level == SOL_SOCKET && m->cmsg_type == SCM_RIGHTS) memcpy(fd, CMSG_DATA(m), sizeof(int));
  if (n < 12 && !read_all(c->fd, (char *)header + n, 12 - (size_t)n)) return false;
  return read_body(c->fd, header[0], &c->body, &c->room);
}

int main(int argc, char **argv) {
  /* ended with what started it, the editor or the sandbox it is shut in
     (which ends with the editor), if that ends first */
  pid_t parent = getppid();
  prctl(PR_SET_PDEATHSIG, SIGKILL);
  if (getppid() != parent) return 0;
  grammar_directories = argv + 1;
  grammar_directory_count = argc - 1;
  signal(SIGPIPE, SIG_IGN);
  /* the memory of each thread's own kept to few places: what this program
     may take is held to a limit, and each place keeps much in reserve */
  mallopt(M_ARENA_MAX, 2);
  /* the first connection: the editor hands the others over it, and stops
     parses with it; this program ends when it ends. What it speaks written
     on it first, so that it is there to be read once anything is answered */
  Connection first = {.fd = 0};
  if (!send_message(&first, 0, OP_VERSION, &(uint32_t){PROTOCOL}, 4)) return 0;
  pthread_attr_t attributes;
  pthread_attr_init(&attributes);
  pthread_attr_setdetachstate(&attributes, PTHREAD_CREATE_DETACHED);
  pthread_attr_setstacksize(&attributes, (size_t)4 << 20);
  pthread_t freer;
  if (pthread_create(&freer, &attributes, freeing, NULL) != 0) _exit(3);
  for (;;) {
    uint32_t header[3];
    int fd;
    if (!read_first(&first, header, &fd)) return 0;
    if (header[2] == OP_CONNECT && fd >= 0) {
      Connection *c = calloc(1, sizeof *c);
      if (!c) _exit(3);
      c->fd = fd;
      pthread_t thread;
      if (pthread_create(&thread, &attributes, serve, c) != 0) _exit(3);
    } else {
      if (fd >= 0) close(fd);
      if (header[2] == OP_CANCEL) parse_stop(word(first.body, header[0], 0), word(first.body, header[0], 1));
    }
  }
}
