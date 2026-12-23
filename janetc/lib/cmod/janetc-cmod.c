/* janetc-cmod: a subset of Janet's C API for native modules loaded by janetc programs.
 *
 * janetc programs are Chez Scheme; they have no Janet VM. This shim gives a module built
 * against janet.h (the copy beside this file, Janet 1.43) the functions it links against,
 * operating on real nanboxed Janet values that live in memory the shim owns. The Chez side
 * (lib/janet/cmod.sls) converts its values to Janet values with the jc_* constructors below,
 * calls a JanetCFunction through jc_call, and converts the result back.
 *
 * Memory: values made while a module's _janet_init runs (its registered functions and defs)
 * are kept for the life of the process. Values made during a call (arguments, results,
 * strings and tuples the function builds) live in an arena freed by jc_end once the
 * Chez side has copied the result, so a module must not keep a Janet value across calls.
 * Arrays, tables and buffers passed in are per-call copies the Chez side copies back after
 * the call. Abstract values live outside the arena (see janet_abstract_begin).
 * janet_panic* longjmp back to jc_call or jc_load, which return the panic value.
 */
#define _GNU_SOURCE
#include "janet.h"
#include <dlfcn.h>
#include <math.h>
#include <stdio.h>

/* ---- allocation ---------------------------------------------------------------------- */
typedef struct Block { struct Block *next; } Block;
static Block *arena = NULL;
static int call_depth = 0; /* native calls (and method calls) in progress, nested via callbacks */
static void sweep_abstracts(void);

static void *jc_alloc(size_t n) {
    Block *b = (Block *) malloc(sizeof(Block) + n + 16);
    if (!b) { JANET_OUT_OF_MEMORY; }
    if (call_depth) { b->next = arena; arena = b; } else b->next = NULL;
    return (void *)(b + 1);
}

/* Frees the blocks allocated since `mark` (an earlier arena head). */
static void release_to(Block *mark) {
    while (arena && arena != mark) { Block *n = arena->next; free(arena); arena = n; }
}

/* ---- panics -------------------------------------------------------------------------- */
static jmp_buf *panic_jmp = NULL;
static Janet panic_value;

void janet_panicv(Janet message) {
    if (!panic_jmp) {
        fprintf(stderr, "janetc-cmod: janet_panic outside a native call\n");
        abort();
    }
    panic_value = message;
    longjmp(*panic_jmp, 1);
}

void janet_signalv(JanetSignal sig, Janet message) {
    (void) sig;
    janet_panicv(message);
}

/* ---- strings and tuples -------------------------------------------------------------- */
/* Janet's own hashes (util.c, the default build), as the order of tables and structs follows
   from them. */
static int32_t hash_u64(uint64_t h) {
    h ^= h >> 33;
    h *= 0xff51afd7ed558ccdULL;
    h ^= h >> 33;
    h *= 0xc4ceb9fe1a85ec53ULL;
    h ^= h >> 33;
    return (int32_t)(h >> 32);
}
static uint64_t hash_round(uint64_t h, uint64_t word) {
    h += word * 0xc2b2ae3d27d4eb4fULL;
    return ((h << 31) | (h >> 33)) * 0x9e3779b185ebca87ULL;
}
static int32_t hash_bytes(const uint8_t *s, int32_t len) {
    uint64_t h = 0x9e3779b97f4a7c15ULL * ((uint64_t) len + 1), tail = 0;
    int32_t i = 0;
    for (; len - i >= 8; i += 8) {
        uint64_t word;
        memcpy(&word, s + i, 8);
        h = hash_round(h, word);
    }
    int32_t r = len - i;
    if (r >= 4) {
        uint32_t lo, hi;
        memcpy(&lo, s + i, 4);
        memcpy(&hi, s + len - 4, 4);
        tail = ((uint64_t) hi << 32) | lo;
    } else if (r > 0) {
        tail = ((uint64_t) s[i] << 16) | ((uint64_t) s[i + r / 2] << 24) | s[len - 1] | ((uint64_t) r << 8);
    }
    return hash_u64(h ^ tail);
}
static int32_t hash_array(const Janet *values, int32_t n) {
    uint64_t h = 0xc2b2ae3d27d4eb4fULL * ((uint64_t) n + 1);
    for (int32_t i = 0; i < n; i++) h = hash_round(h, (uint32_t) janet_hash(values[i]));
    return hash_u64(h);
}

uint8_t *janet_string_begin(int32_t length) {
    JanetStringHead *head = (JanetStringHead *) jc_alloc(sizeof(JanetStringHead) + (size_t) length + 1);
    head->gc.flags = 0;
    head->length = length;
    head->hash = 0;
    uint8_t *data = (uint8_t *) head->data;
    data[length] = 0;
    return data;
}

JanetString janet_string_end(uint8_t *str) {
    janet_string_head(str)->hash = hash_bytes(str, janet_string_length(str));
    return str;
}

JanetString janet_string(const uint8_t *buf, int32_t len) {
    uint8_t *s = janet_string_begin(len);
    if (len) memcpy(s, buf, (size_t) len);
    return janet_string_end(s);
}

JanetString janet_cstring(const char *cstring) {
    return janet_string((const uint8_t *) cstring, (int32_t) strlen(cstring));
}

JanetSymbol janet_symbol(const uint8_t *str, int32_t len) { return janet_string(str, len); }
JanetSymbol janet_csymbol(const char *str) { return janet_cstring(str); }

Janet *janet_tuple_begin(int32_t length) {
    JanetTupleHead *head = (JanetTupleHead *) jc_alloc(sizeof(JanetTupleHead) + sizeof(Janet) * (size_t) length);
    head->gc.flags = 0;
    head->length = length;
    head->hash = 0;
    head->sm_line = -1;
    head->sm_column = -1;
    return (Janet *) head->data;
}

JanetTuple janet_tuple_end(Janet *tuple) {
    janet_tuple_head(tuple)->hash = hash_array(tuple, janet_tuple_length(tuple));
    return tuple;
}

JanetTuple janet_tuple_n(const Janet *values, int32_t n) {
    Janet *t = janet_tuple_begin(n);
    if (n) memcpy(t, values, sizeof(Janet) * (size_t) n);
    return janet_tuple_end(t);
}

#undef janet_string_head
#undef janet_tuple_head
JanetStringHead *janet_string_head(JanetString s) {
    return (JanetStringHead *)((char *) s - offsetof(JanetStringHead, data));
}
JanetTupleHead *janet_tuple_head(JanetTuple t) {
    return (JanetTupleHead *)((char *) t - offsetof(JanetTupleHead, data));
}

/* ---- the ABI copies of the nanbox helpers (janet.h inlines them for C99 modules) ------ */
#undef janet_nanbox_to_pointer
#undef janet_nanbox_from_pointer
#undef janet_nanbox_from_cpointer
#undef janet_nanbox_from_double
#undef janet_nanbox_from_bits
void *janet_nanbox_to_pointer(Janet x) { return janet_nanbox_to_pointer_inline(x); }
Janet janet_nanbox_from_pointer(void *p, uint64_t tagmask) { return janet_nanbox_from_cpointer_inline(p, tagmask); }
Janet janet_nanbox_from_cpointer(const void *p, uint64_t tagmask) { return janet_nanbox_from_cpointer_inline(p, tagmask); }
Janet janet_nanbox_from_double(double d) { return janet_nanbox_from_double_inline(d); }
Janet janet_nanbox_from_bits(uint64_t bits) { return janet_nanbox_from_bits_inline(bits); }
#define janet_nanbox_to_pointer(x) janet_nanbox_to_pointer_inline(x)
#define janet_nanbox_from_pointer(p, t) janet_nanbox_from_cpointer_inline((p), (t))
#define janet_nanbox_from_cpointer(p, t) janet_nanbox_from_cpointer_inline((p), (t))
#define janet_nanbox_from_double(d) janet_nanbox_from_double_inline(d)
#define janet_nanbox_from_bits(b) janet_nanbox_from_bits_inline(b)

#undef janet_wrap_integer
#undef janet_unwrap_integer
Janet janet_wrap_integer(int32_t x) { return janet_wrap_number((double) x); }
int32_t janet_unwrap_integer(Janet x) { return (int32_t) janet_unwrap_number(x); }
#define janet_wrap_integer(x) janet_wrap_number((int32_t)(x))
#define janet_unwrap_integer(x) ((int32_t) janet_unwrap_number(x))

const char *const janet_type_names[16] = {
    "number", "nil", "boolean", "fiber", "string", "symbol", "keyword", "array",
    "tuple", "table", "struct", "buffer", "function", "cfunction", "abstract", "pointer"
};

/* ---- describe and format (the part of pp.c error messages use) ----------------------- */
typedef struct { char *d; size_t n, cap; } Buf;
static void bput(Buf *b, const char *s, size_t n) {
    if (b->n + n + 1 > b->cap) {
        size_t cap = b->cap ? b->cap * 2 : 64;
        while (cap < b->n + n + 1) cap *= 2;
        b->d = (char *) realloc(b->d, cap);
        if (!b->d) { JANET_OUT_OF_MEMORY; }
        b->cap = cap;
    }
    memcpy(b->d + b->n, s, n);
    b->n += n;
    b->d[b->n] = 0;
}
static void bputs(Buf *b, const char *s) { bput(b, s, strlen(s)); }

static void put_number(Buf *b, double x) {
    char tmp[64];
    if (x == 0.0) { bputs(b, "0"); return; }
    snprintf(tmp, sizeof tmp,
             (x == floor(x) && x <= JANET_INTMAX_DOUBLE && x >= JANET_INTMIN_DOUBLE) ? "%.0f" : "%.15g", x);
    bputs(b, tmp);
}

static void describe(Buf *b, Janet x, int depth) {
    switch (janet_type(x)) {
        case JANET_NUMBER: put_number(b, janet_unwrap_number(x)); return;
        case JANET_NIL: bputs(b, "nil"); return;
        case JANET_BOOLEAN: bputs(b, janet_unwrap_boolean(x) ? "true" : "false"); return;
        case JANET_KEYWORD: bputs(b, ":"); /* fallthrough */
        case JANET_SYMBOL: {
            const uint8_t *s = janet_unwrap_string(x);
            bput(b, (const char *) s, (size_t) janet_string_length(s));
            return;
        }
        case JANET_STRING: {
            const uint8_t *s = janet_unwrap_string(x);
            int32_t len = janet_string_length(s);
            bputs(b, "\"");
            for (int32_t i = 0; i < len; i++) {
                char tmp[8];
                uint8_t c = s[i];
                switch (c) {
                    case '"': bputs(b, "\\\""); break;
                    case '\\': bputs(b, "\\\\"); break;
                    case '\n': bputs(b, "\\n"); break;
                    case '\r': bputs(b, "\\r"); break;
                    case '\t': bputs(b, "\\t"); break;
                    case 0: bputs(b, "\\0"); break;
                    default:
                        if (c < 32 || c == 127) { snprintf(tmp, sizeof tmp, "\\x%02X", c); bputs(b, tmp); }
                        else bput(b, (const char *) &c, 1);
                }
            }
            bputs(b, "\"");
            return;
        }
        case JANET_BUFFER: {
            JanetBuffer *buf = janet_unwrap_buffer(x);
            bputs(b, "@");
            describe(b, janet_wrap_string(janet_string(buf->data, buf->count)), depth);
            return;
        }
        case JANET_ABSTRACT: {
            void *p = janet_unwrap_abstract(x);
            char tmp[64];
            bputs(b, "<");
            bputs(b, janet_abstract_type(p)->name);
            snprintf(tmp, sizeof tmp, " %p>", p);
            bputs(b, tmp);
            return;
        }
        case JANET_TUPLE: {
            const Janet *t = janet_unwrap_tuple(x);
            int32_t len = janet_tuple_length(t);
            if (depth > 8) { bputs(b, "(...)"); return; }
            bputs(b, "(");
            for (int32_t i = 0; i < len; i++) {
                if (i) bputs(b, " ");
                describe(b, t[i], depth + 1);
            }
            bputs(b, ")");
            return;
        }
        default: {
            char tmp[64];
            snprintf(tmp, sizeof tmp, "<%s %p>", janet_type_names[janet_type(x)], janet_unwrap_pointer(x));
            bputs(b, tmp);
        }
    }
}

static void tostring(Buf *b, Janet x) {
    switch (janet_type(x)) {
        case JANET_NIL: return;
        case JANET_STRING: case JANET_SYMBOL: case JANET_KEYWORD: {
            const uint8_t *s = janet_unwrap_string(x);
            bput(b, (const char *) s, (size_t) janet_string_length(s));
            return;
        }
        default: describe(b, x, 0);
    }
}

static void pushtypes(Buf *b, int types) {
    int first = 1, i = 0;
    while (types) {
        if (1 & types) {
            if (first) first = 0; else bputs(b, (types == 1) ? " or " : ", ");
            bputs(b, janet_type_names[i]);
        }
        i++;
        types >>= 1;
    }
}

/* Janet's printf-like formatting: %d %i (int32), %D %I (int64), %x %X %o %u (uint64),
   floating conversions, %c, %s, %S, %v, %V, %t, %T, %%; flags and widths go to snprintf. */
static void formatv(Buf *b, const char *fmt, va_list args) {
    for (const char *p = fmt; *p; p++) {
        if (*p != '%') { bput(b, p, 1); continue; }
        char spec[32]; size_t sn = 0; spec[sn++] = '%';
        p++;
        while (*p && strchr("-+ #0123456789.", *p) && sn < 20) spec[sn++] = *p++;
        if (!*p) break;
        char tmp[512];
        switch (*p) {
            case '%': bputs(b, "%"); break;
            case 'c': spec[sn++] = 'c'; spec[sn] = 0; snprintf(tmp, sizeof tmp, spec, va_arg(args, int)); bputs(b, tmp); break;
            case 'd': case 'i': memcpy(spec + sn, "lld", 4); snprintf(tmp, sizeof tmp, spec, (long long) va_arg(args, int32_t)); bputs(b, tmp); break;
            case 'D': case 'I': memcpy(spec + sn, "lld", 4); snprintf(tmp, sizeof tmp, spec, (long long) va_arg(args, int64_t)); bputs(b, tmp); break;
            case 'x': case 'X': case 'o': case 'u':
                spec[sn++] = 'l'; spec[sn++] = 'l'; spec[sn++] = *p; spec[sn] = 0;
                snprintf(tmp, sizeof tmp, spec, (unsigned long long) va_arg(args, uint64_t)); bputs(b, tmp); break;
            case 'a': case 'A': case 'e': case 'E': case 'f': case 'g': case 'G':
                spec[sn++] = *p; spec[sn] = 0; snprintf(tmp, sizeof tmp, spec, va_arg(args, double)); bputs(b, tmp); break;
            case 's': case 'S': { const char *s = va_arg(args, const char *); bputs(b, s ? s : "(null)"); break; }
            case 'v': describe(b, va_arg(args, Janet), 0); break;
            case 'V': tostring(b, va_arg(args, Janet)); break;
            case 't': bputs(b, janet_type_names[janet_type(va_arg(args, Janet))]); break;
            case 'T': pushtypes(b, va_arg(args, int)); break;
            default: bput(b, p, 1);
        }
    }
}

void janet_panicf(const char *format, ...) {
    Buf b = {0};
    va_list args;
    va_start(args, format);
    formatv(&b, format, args);
    va_end(args);
    JanetString s = janet_string((const uint8_t *)(b.d ? b.d : ""), (int32_t) b.n);
    free(b.d);
    janet_panicv(janet_wrap_string(s));
}

void janet_panic(const char *message) { janet_panicv(janet_cstringv(message)); }
void janet_panics(const uint8_t *message) { janet_panicv(janet_wrap_string(message)); }
void janet_panic_type(Janet x, int32_t n, int expected) {
    janet_panicf("bad slot #%d, expected %T, got %v", n, expected, x);
}

/* ---- argument checking (capi.c) ------------------------------------------------------ */
void janet_fixarity(int32_t arity, int32_t fix) {
    if (arity != fix) janet_panicf("arity mismatch, expected %d, got %d", fix, arity);
}
void janet_arity(int32_t arity, int32_t min, int32_t max) {
    if (min >= 0 && arity < min) janet_panicf("arity mismatch, expected at least %d, got %d", min, arity);
    if (max >= 0 && arity > max) janet_panicf("arity mismatch, expected at most %d, got %d", max, arity);
}

int janet_checkint(Janet x) {
    if (!janet_checktype(x, JANET_NUMBER)) return 0;
    double d = janet_unwrap_number(x);
    return d >= INT32_MIN && d <= INT32_MAX && d == (int32_t) d;
}
int janet_checkint64(Janet x) {
    if (!janet_checktype(x, JANET_NUMBER)) return 0;
    double d = janet_unwrap_number(x);
    return janet_checkint64range(d);
}
int janet_checksize(Janet x) {
    if (!janet_checktype(x, JANET_NUMBER)) return 0;
    double d = janet_unwrap_number(x);
    return d >= 0 && d <= JANET_INTMAX_DOUBLE && d == (double)(size_t) d;
}
int (janet_checktypes)(Janet x, int typeflags) { return typeflags & (1 << janet_type(x)); }

#define GETTER(name, NAME, type) \
type janet_get##name(const Janet *argv, int32_t n) { \
    Janet x = argv[n]; \
    if (!janet_checktype(x, JANET_##NAME)) janet_panic_type(x, n, JANET_TFLAG_##NAME); \
    return janet_unwrap_##name(x); \
}
GETTER(number, NUMBER, double)
GETTER(tuple, TUPLE, const Janet *)
GETTER(string, STRING, const uint8_t *)
GETTER(keyword, KEYWORD, const uint8_t *)
GETTER(symbol, SYMBOL, const uint8_t *)
GETTER(boolean, BOOLEAN, int)
GETTER(array, ARRAY, JanetArray *)
GETTER(table, TABLE, JanetTable *)
GETTER(struct, STRUCT, JanetStruct)
GETTER(buffer, BUFFER, JanetBuffer *)
GETTER(pointer, POINTER, void *)
#undef GETTER

#define OPT(name, NAME, type) \
type janet_opt##name(const Janet *argv, int32_t argc, int32_t n, type dflt) { \
    if (n >= argc || janet_checktype(argv[n], JANET_NIL)) return dflt; \
    return janet_get##name(argv, n); \
}
OPT(number, NUMBER, double)
OPT(tuple, TUPLE, const Janet *)
OPT(string, STRING, const uint8_t *)
OPT(keyword, KEYWORD, const uint8_t *)
OPT(symbol, SYMBOL, const uint8_t *)
OPT(boolean, BOOLEAN, int)
OPT(struct, STRUCT, JanetStruct)
#undef OPT

int32_t janet_getinteger(const Janet *argv, int32_t n) {
    Janet x = argv[n];
    if (!janet_checkint(x)) janet_panicf("bad slot #%d, expected 32 bit signed integer, got %v", n, x);
    return janet_unwrap_integer(x);
}
int64_t janet_getinteger64(const Janet *argv, int32_t n) {
    Janet x = argv[n];
    if (!janet_checkint64(x)) janet_panicf("bad slot #%d, expected 64 bit signed integer, got %v", n, x);
    return (int64_t) janet_unwrap_number(x);
}
int32_t janet_getnat(const Janet *argv, int32_t n) {
    Janet x = argv[n];
    if (!janet_checkint(x) || janet_unwrap_integer(x) < 0)
        janet_panicf("bad slot #%d, expected non-negative 32 bit signed integer, got %v", n, x);
    return janet_unwrap_integer(x);
}
size_t janet_getsize(const Janet *argv, int32_t n) {
    Janet x = argv[n];
    if (!janet_checksize(x)) janet_panicf("bad slot #%d, expected size, got %v", n, x);
    return (size_t) janet_unwrap_number(x);
}
int32_t janet_optinteger(const Janet *argv, int32_t argc, int32_t n, int32_t dflt) {
    if (n >= argc || janet_checktype(argv[n], JANET_NIL)) return dflt;
    return janet_getinteger(argv, n);
}
int32_t janet_optnat(const Janet *argv, int32_t argc, int32_t n, int32_t dflt) {
    if (n >= argc || janet_checktype(argv[n], JANET_NIL)) return dflt;
    return janet_getnat(argv, n);
}
int64_t janet_optinteger64(const Janet *argv, int32_t argc, int32_t n, int64_t dflt) {
    if (n >= argc || janet_checktype(argv[n], JANET_NIL)) return dflt;
    return janet_getinteger64(argv, n);
}

static int has_nul(const uint8_t *s, int32_t len) { return memchr(s, 0, (size_t) len) != NULL; }
const char *janet_getcstring(const Janet *argv, int32_t n) {
    if (!janet_checktype(argv[n], JANET_STRING)) janet_panic_type(argv[n], n, JANET_TFLAG_STRING);
    return janet_getcbytes(argv, n);
}
const char *janet_getcbytes(const Janet *argv, int32_t n) {
    JanetByteView v = janet_getbytes(argv, n);
    if (has_nul(v.bytes, v.len)) janet_panic("bytes contain embedded 0s");
    return (const char *) v.bytes;
}
const char *janet_optcstring(const Janet *argv, int32_t argc, int32_t n, const char *dflt) {
    if (n >= argc || janet_checktype(argv[n], JANET_NIL)) return dflt;
    return janet_getcstring(argv, n);
}

JanetView janet_getindexed(const Janet *argv, int32_t n) {
    Janet x = argv[n];
    JanetView view;
    if (janet_checktype(x, JANET_ARRAY)) {
        JanetArray *a = janet_unwrap_array(x);
        view.items = a->data;
        view.len = a->count;
        return view;
    }
    if (!janet_checktype(x, JANET_TUPLE)) janet_panic_type(x, n, JANET_TFLAG_INDEXED);
    view.items = janet_unwrap_tuple(x);
    view.len = janet_tuple_length(view.items);
    return view;
}
JanetByteView janet_getbytes(const Janet *argv, int32_t n) {
    Janet x = argv[n];
    JanetByteView view;
    if (janet_checktype(x, JANET_BUFFER)) {
        JanetBuffer *b = janet_unwrap_buffer(x);
        view.bytes = b->data;
        view.len = b->count;
        return view;
    }
    if (!janet_checktypes(x, JANET_TFLAG_STRING | JANET_TFLAG_SYMBOL | JANET_TFLAG_KEYWORD))
        janet_panic_type(x, n, JANET_TFLAG_BYTES);
    view.bytes = janet_unwrap_string(x);
    view.len = janet_string_length(view.bytes);
    return view;
}

static int strlike_eq(JanetType t, Janet x, const char *c) {
    if (janet_type(x) != t) return 0;
    const uint8_t *s = janet_unwrap_string(x);
    size_t len = strlen(c);
    return (size_t) janet_string_length(s) == len && !memcmp(s, c, len);
}
int janet_keyeq(Janet x, const char *c) { return strlike_eq(JANET_KEYWORD, x, c); }
int janet_streq(Janet x, const char *c) { return strlike_eq(JANET_STRING, x, c); }
int janet_symeq(Janet x, const char *c) { return strlike_eq(JANET_SYMBOL, x, c); }

/* ---- registration -------------------------------------------------------------------- */
typedef struct { char *name; Janet value; } Entry;
static Entry *entries = NULL;
static int32_t nentries = 0, centries = 0;

static char *dupname(const char *prefix, const char *name) {
    size_t pl = prefix ? strlen(prefix) + 1 : 0, nl = strlen(name);
    char *s = (char *) malloc(pl + nl + 1);
    if (!s) { JANET_OUT_OF_MEMORY; }
    if (prefix) { memcpy(s, prefix, pl - 1); s[pl - 1] = '/'; }
    memcpy(s + pl, name, nl + 1);
    return s;
}
static void add_entry(const char *prefix, const char *name, Janet value) {
    if (nentries == centries) {
        centries = centries ? centries * 2 : 16;
        entries = (Entry *) realloc(entries, sizeof(Entry) * (size_t) centries);
        if (!entries) { JANET_OUT_OF_MEMORY; }
    }
    entries[nentries].name = dupname(prefix, name);
    entries[nentries].value = value;
    nentries++;
}

void janet_def_sm(JanetTable *env, const char *name, Janet val, const char *doc, const char *file, int32_t line) {
    (void) env; (void) doc; (void) file; (void) line;
    add_entry(NULL, name, val);
}
void janet_def(JanetTable *env, const char *name, Janet value, const char *doc) {
    janet_def_sm(env, name, value, doc, NULL, 0);
}
void janet_cfuns(JanetTable *env, const char *regprefix, const JanetReg *cfuns) {
    (void) env; (void) regprefix;
    for (; cfuns->name; cfuns++) add_entry(NULL, cfuns->name, janet_wrap_cfunction(cfuns->cfun));
}
void janet_cfuns_ext(JanetTable *env, const char *regprefix, const JanetRegExt *cfuns) {
    (void) env; (void) regprefix;
    for (; cfuns->name; cfuns++) add_entry(NULL, cfuns->name, janet_wrap_cfunction(cfuns->cfun));
}
void janet_cfuns_prefix(JanetTable *env, const char *regprefix, const JanetReg *cfuns) {
    (void) env;
    for (; cfuns->name; cfuns++) add_entry(regprefix, cfuns->name, janet_wrap_cfunction(cfuns->cfun));
}
void janet_cfuns_ext_prefix(JanetTable *env, const char *regprefix, const JanetRegExt *cfuns) {
    (void) env;
    for (; cfuns->name; cfuns++) add_entry(regprefix, cfuns->name, janet_wrap_cfunction(cfuns->cfun));
}

/* ---- the interface lib/janet/cmod.sls calls ------------------------------------------ */
static char load_error[512];
const char *jc_load_error(void) { return load_error; }

/* Loads a module and runs its _janet_init. Returns the index of its first registry entry,
   or -1 with jc_load_error set (or -2 when init panicked: jc_panic_value holds the value).
   The module resolves janet_* against this library, which must therefore be global. */
int32_t jc_load(const char *path) {
    Dl_info self;
    if (dladdr((void *) &jc_load, &self) && self.dli_fname)
        dlopen(self.dli_fname, RTLD_NOW | RTLD_GLOBAL | RTLD_NOLOAD);
    void *lib = dlopen(path, RTLD_NOW | RTLD_LOCAL);
    if (!lib) { snprintf(load_error, sizeof load_error, "%s", dlerror()); return -1; }
    JanetModule init = (JanetModule) dlsym(lib, "_janet_init");
    if (!init) { snprintf(load_error, sizeof load_error, "could not find the _janet_init symbol"); return -1; }
    JanetModconf getter = (JanetModconf) dlsym(lib, "_janet_mod_config");
    if (!getter) { snprintf(load_error, sizeof load_error, "could not find the _janet_mod_config symbol"); return -1; }
    JanetBuildConfig modconf = getter(), host = janet_config_current();
    if (host.major != modconf.major || host.minor != modconf.minor || host.bits != modconf.bits) {
        snprintf(load_error, sizeof load_error,
                 "config mismatch - host %d.%.d.%d(%.4x) vs. module %d.%d.%d(%.4x) - native needs to be recompiled!",
                 host.major, host.minor, host.patch, host.bits,
                 modconf.major, modconf.minor, modconf.patch, modconf.bits);
        return -1;
    }
    int32_t first = nentries;
    jmp_buf buf;
    jmp_buf *saved = panic_jmp;
    panic_jmp = &buf;
    if (setjmp(buf)) { panic_jmp = saved; return -2; }
    init(NULL);
    panic_jmp = saved;
    return first;
}
int32_t jc_entry_count(void) { return nentries; }
const char *jc_entry_name(int32_t i) { return entries[i].name; }
uint64_t jc_entry_value(int32_t i) { return entries[i].value.u64; }
uint64_t jc_panic_value(void) { return panic_value.u64; }

/* Calls f with argc values at argv; returns 0 and stores the result in *out, or 1 and
   stores the panic value. Call jc_end once the result has been read. */
int jc_call(JanetCFunction f, int32_t argc, Janet *argv, Janet *out) {
    jmp_buf buf;
    jmp_buf *saved = panic_jmp;
    panic_jmp = &buf;
    if (setjmp(buf)) { panic_jmp = saved; *out = panic_value; return 1; }
    *out = f(argc, argv);
    panic_jmp = saved;
    return 0;
}

/* Arguments are built in the call arena. Calls nest when a module calls back into the
   program (janet_call) and the program calls a native function again: jc_begin returns the
   arena mark that the matching jc_end frees back to. Abstract values made during a call are
   swept when the outermost call ends. */
void *jc_begin(void) { call_depth++; return arena; }
void jc_end(void *mark) {
    call_depth--;
    if (!call_depth) sweep_abstracts();
    release_to((Block *) mark);
}
Janet *jc_args(int32_t n) { return (Janet *) jc_alloc(sizeof(Janet) * (size_t)(n ? n : 1)); }

int jc_type(uint64_t v) { Janet x; x.u64 = v; return (int) janet_type(x); }
double jc_number(uint64_t v) { Janet x; x.u64 = v; return janet_unwrap_number(x); }
int jc_boolean(uint64_t v) { Janet x; x.u64 = v; return (int) janet_unwrap_boolean(x); }
int32_t jc_length(uint64_t v) {
    Janet x; x.u64 = v;
    return janet_checktype(x, JANET_TUPLE) ? janet_tuple_length(janet_unwrap_tuple(x))
                                           : janet_string_length(janet_unwrap_string(x));
}
void jc_bytes(uint64_t v, uint8_t *dst) {
    Janet x; x.u64 = v;
    const uint8_t *s = janet_unwrap_string(x);
    memcpy(dst, s, (size_t) janet_string_length(s));
}
uint64_t jc_tuple_ref(uint64_t v, int32_t i) { Janet x; x.u64 = v; return janet_unwrap_tuple(x)[i].u64; }
void *jc_pointer(uint64_t v) { Janet x; x.u64 = v; return janet_unwrap_pointer(x); }

uint64_t jc_wrap_number(double d) { return janet_wrap_number(d).u64; }
uint64_t jc_wrap_nil(void) { return janet_wrap_nil().u64; }
uint64_t jc_wrap_boolean(int b) { return janet_wrap_boolean(b).u64; }
uint64_t jc_wrap_bytes(int type, const uint8_t *s, int32_t len) {
    JanetString str = janet_string(s, len);
    switch (type) {
        case JANET_SYMBOL: return janet_wrap_symbol(str).u64;
        case JANET_KEYWORD: return janet_wrap_keyword(str).u64;
        default: return janet_wrap_string(str).u64;
    }
}
uint64_t jc_wrap_cfunction(void *f) { return janet_wrap_cfunction((JanetCFunction) f).u64; }
Janet *jc_tuple_begin(int32_t n) { return janet_tuple_begin(n); }
uint64_t jc_tuple_end(Janet *t) { return janet_wrap_tuple(janet_tuple_end(t)).u64; }

/* ---- arrays, buffers, tables, structs (array.c, buffer.c, table.c, struct.c) ----------
 * Storage comes from jc_alloc, so containers made during a call share the call arena; growing
 * one allocates a fresh block (the old one is freed with the arena). Arrays, buffers and
 * tables the caller passes in are copies the Chez side made for this call: it copies their
 * contents back after the call returns (or panics), so mutation is visible to the caller. */
static void *jc_grow(void *old, size_t oldn, size_t newn) {
    void *p = jc_alloc(newn);
    if (oldn) memcpy(p, old, oldn);
    return p;
}

int32_t janet_hash(Janet x);
int janet_equals(Janet x, Janet y);

JanetArray *janet_array(int32_t capacity) {
    JanetArray *a = (JanetArray *) jc_alloc(sizeof(JanetArray));
    a->gc.flags = 0;
    a->count = 0;
    a->capacity = capacity > 0 ? capacity : 0;
    a->data = a->capacity ? (Janet *) jc_alloc(sizeof(Janet) * (size_t) a->capacity) : NULL;
    return a;
}
JanetArray *janet_array_n(const Janet *elements, int32_t n) {
    JanetArray *a = janet_array(n);
    if (n) memcpy(a->data, elements, sizeof(Janet) * (size_t) n);
    a->count = n;
    return a;
}
void janet_array_ensure(JanetArray *array, int32_t capacity, int32_t growth) {
    if (capacity <= array->capacity) return;
    int64_t nc = (int64_t) capacity * growth;
    if (nc > INT32_MAX) nc = INT32_MAX;
    array->data = (Janet *) jc_grow(array->data, sizeof(Janet) * (size_t) array->count, sizeof(Janet) * (size_t) nc);
    array->capacity = (int32_t) nc;
}
void janet_array_setcount(JanetArray *array, int32_t count) {
    if (count < 0) return;
    if (count > array->count) {
        janet_array_ensure(array, count, 1);
        for (int32_t i = array->count; i < count; i++) array->data[i] = janet_wrap_nil();
    }
    array->count = count;
}
void janet_array_push(JanetArray *array, Janet x) {
    if (array->count == INT32_MAX) janet_panic("array overflow");
    janet_array_ensure(array, array->count + 1, 2);
    array->data[array->count++] = x;
}
Janet janet_array_pop(JanetArray *array) {
    return array->count ? array->data[--array->count] : janet_wrap_nil();
}
Janet janet_array_peek(JanetArray *array) {
    return array->count ? array->data[array->count - 1] : janet_wrap_nil();
}

/* Buffers keep one spare byte, kept 0, after count so janet_getcbytes can return the data. */
JanetBuffer *janet_buffer_init(JanetBuffer *buffer, int32_t capacity) {
    if (capacity < 4) capacity = 4;
    buffer->gc.flags = 0;
    buffer->count = 0;
    buffer->capacity = capacity;
    buffer->data = (uint8_t *) jc_alloc((size_t) capacity + 1);
    buffer->data[0] = 0;
    return buffer;
}
JanetBuffer *janet_buffer(int32_t capacity) {
    return janet_buffer_init((JanetBuffer *) jc_alloc(sizeof(JanetBuffer)), capacity);
}
void janet_buffer_deinit(JanetBuffer *buffer) { (void) buffer; }
void janet_buffer_ensure(JanetBuffer *buffer, int32_t capacity, int32_t growth) {
    if (capacity <= buffer->capacity) return;
    int64_t nc = (int64_t) capacity * growth;
    if (nc > INT32_MAX - 1) nc = INT32_MAX - 1;
    buffer->data = (uint8_t *) jc_grow(buffer->data, (size_t) buffer->count + 1, (size_t) nc + 1);
    buffer->capacity = (int32_t) nc;
}
void janet_buffer_extra(JanetBuffer *buffer, int32_t n) {
    if (n < 0 || (int64_t) buffer->count + n > INT32_MAX - 1) janet_panic("buffer overflow");
    int32_t need = buffer->count + n;
    if (need > buffer->capacity) janet_buffer_ensure(buffer, need, 2);
}
void janet_buffer_setcount(JanetBuffer *buffer, int32_t count) {
    if (count < 0) return;
    if (count > buffer->count) {
        janet_buffer_extra(buffer, count - buffer->count);
        memset(buffer->data + buffer->count, 0, (size_t)(count - buffer->count));
    }
    buffer->count = count;
    buffer->data[count] = 0;
}
void janet_buffer_push_bytes(JanetBuffer *buffer, const uint8_t *string, int32_t len) {
    if (len <= 0) return;
    janet_buffer_extra(buffer, len);
    memmove(buffer->data + buffer->count, string, (size_t) len);
    buffer->count += len;
    buffer->data[buffer->count] = 0;
}
void janet_buffer_push_string(JanetBuffer *buffer, JanetString string) {
    janet_buffer_push_bytes(buffer, string, janet_string_length(string));
}
void janet_buffer_push_cstring(JanetBuffer *buffer, const char *cstring) {
    janet_buffer_push_bytes(buffer, (const uint8_t *) cstring, (int32_t) strlen(cstring));
}
void janet_buffer_push_u8(JanetBuffer *buffer, uint8_t x) { janet_buffer_push_bytes(buffer, &x, 1); }
/* Little-endian, as buffer.c writes them on the little-endian hosts it runs on. */
void janet_buffer_push_u16(JanetBuffer *buffer, uint16_t x) {
    uint8_t b[2] = { (uint8_t) x, (uint8_t)(x >> 8) };
    janet_buffer_push_bytes(buffer, b, 2);
}
void janet_buffer_push_u32(JanetBuffer *buffer, uint32_t x) {
    uint8_t b[4];
    for (int i = 0; i < 4; i++) b[i] = (uint8_t)(x >> (8 * i));
    janet_buffer_push_bytes(buffer, b, 4);
}
void janet_buffer_push_u64(JanetBuffer *buffer, uint64_t x) {
    uint8_t b[8];
    for (int i = 0; i < 8; i++) b[i] = (uint8_t)(x >> (8 * i));
    janet_buffer_push_bytes(buffer, b, 8);
}
JanetBuffer *janet_optbuffer(const Janet *argv, int32_t argc, int32_t n, int32_t dflt_len) {
    if (n >= argc || janet_checktype(argv[n], JANET_NIL)) return janet_buffer(dflt_len);
    return janet_getbuffer(argv, n);
}
JanetArray *janet_optarray(const Janet *argv, int32_t argc, int32_t n, int32_t dflt_len) {
    if (n >= argc || janet_checktype(argv[n], JANET_NIL)) return janet_array(dflt_len);
    return janet_getarray(argv, n);
}

/* Hashing and equality (value.c): strings, symbols, keywords, tuples and structs by content,
   numbers by value, everything else by identity. */
int32_t janet_hash(Janet x) {
    switch (janet_type(x)) {
        case JANET_NIL: return 0;
        case JANET_BOOLEAN: return janet_unwrap_boolean(x);
        case JANET_STRING: case JANET_SYMBOL: case JANET_KEYWORD: return janet_string_hash(janet_unwrap_string(x));
        case JANET_NUMBER: {
            double d = janet_unwrap_number(x) + 0.0; /* -0 and 0 are equal */
            uint64_t bits; memcpy(&bits, &d, 8);
            return hash_u64(bits);
        }
        case JANET_TUPLE: return janet_tuple_hash(janet_unwrap_tuple(x));
        case JANET_STRUCT: return janet_struct_hash(janet_unwrap_struct(x));
        default: return hash_u64((uint64_t)(uintptr_t) janet_unwrap_pointer(x));
    }
}
int janet_equals(Janet x, Janet y) {
    if (janet_type(x) != janet_type(y)) return 0;
    switch (janet_type(x)) {
        case JANET_NIL: return 1;
        case JANET_BOOLEAN: return janet_unwrap_boolean(x) == janet_unwrap_boolean(y);
        case JANET_NUMBER: return janet_unwrap_number(x) == janet_unwrap_number(y);
        case JANET_STRING: case JANET_SYMBOL: case JANET_KEYWORD: {
            const uint8_t *a = janet_unwrap_string(x), *b = janet_unwrap_string(y);
            return a == b || (janet_string_length(a) == janet_string_length(b)
                              && !memcmp(a, b, (size_t) janet_string_length(a)));
        }
        case JANET_TUPLE: {
            const Janet *a = janet_unwrap_tuple(x), *b = janet_unwrap_tuple(y);
            if (janet_tuple_length(a) != janet_tuple_length(b)) return 0;
            for (int32_t i = 0; i < janet_tuple_length(a); i++) if (!janet_equals(a[i], b[i])) return 0;
            return 1;
        }
        case JANET_STRUCT: {
            JanetStruct a = janet_unwrap_struct(x), b = janet_unwrap_struct(y);
            if (janet_struct_length(a) != janet_struct_length(b)) return 0;
            for (int32_t i = 0; i < janet_struct_capacity(a); i++) {
                if (janet_checktype(a[i].key, JANET_NIL)) continue;
                if (!janet_equals(a[i].value, janet_struct_rawget(b, a[i].key))) return 0;
            }
            return 1;
        }
        default: return janet_unwrap_pointer(x) == janet_unwrap_pointer(y);
    }
}

/* Open addressing over JanetKV buckets: an empty bucket has key and value nil, a deleted one
   key nil and value false, as in Janet (so janet_dictionary_next and loops over capacity work). */
static int32_t tablen(int32_t n) { /* the smallest power of two above n */
    int32_t c = 1;
    while (c <= n) c <<= 1;
    return c;
}
/* The bucket of key, or the empty one that ends the search. */
static JanetKV *dict_find(JanetKV *buckets, int32_t cap, Janet key) {
    uint32_t i = (uint32_t) janet_hash(key);
    for (;; i++) {
        JanetKV *kv = buckets + (i & (uint32_t)(cap - 1));
        if (janet_checktype(kv->key, JANET_NIL) ? janet_checktype(kv->value, JANET_NIL) : janet_equals(kv->key, key)) return kv;
    }
}
static JanetKV *new_buckets(int32_t cap) {
    JanetKV *d = (JanetKV *) jc_alloc(sizeof(JanetKV) * (size_t) cap);
    for (int32_t i = 0; i < cap; i++) { d[i].key = janet_wrap_nil(); d[i].value = janet_wrap_nil(); }
    return d;
}

JanetTable *janet_table_init(JanetTable *table, int32_t capacity) {
    table->gc.flags = 0;
    table->count = 0;
    table->deleted = 0;
    table->proto = NULL;
    table->capacity = tablen(capacity);
    table->data = new_buckets(table->capacity);
    return table;
}
JanetTable *janet_table_init_raw(JanetTable *table, int32_t capacity) { return janet_table_init(table, capacity); }
void janet_table_deinit(JanetTable *table) { (void) table; }
JanetTable *janet_table(int32_t capacity) {
    return janet_table_init((JanetTable *) jc_alloc(sizeof(JanetTable)), capacity);
}
JanetTable *janet_opttable(const Janet *argv, int32_t argc, int32_t n, int32_t dflt_len) {
    if (n >= argc || janet_checktype(argv[n], JANET_NIL)) return janet_table(dflt_len);
    return janet_gettable(argv, n);
}
static int find_live(JanetKV *kv) { return !janet_checktype(kv->key, JANET_NIL); }
JanetKV *janet_table_find(JanetTable *t, Janet key) {
    JanetKV *kv = dict_find(t->data, t->capacity, key);
    return find_live(kv) ? kv : NULL;
}
Janet janet_table_rawget(JanetTable *t, Janet key) {
    JanetKV *kv = janet_table_find(t, key);
    return kv ? kv->value : janet_wrap_nil();
}
Janet janet_table_get_ex(JanetTable *t, Janet key, JanetTable **which) {
    for (int depth = 0; t && depth < 200; t = t->proto, depth++) {
        JanetKV *kv = janet_table_find(t, key);
        if (kv) { if (which) *which = t; return kv->value; }
    }
    return janet_wrap_nil();
}
Janet janet_table_get(JanetTable *t, Janet key) { return janet_table_get_ex(t, key, NULL); }
Janet janet_table_remove(JanetTable *t, Janet key) {
    JanetKV *kv = janet_table_find(t, key);
    if (!kv) return janet_wrap_nil();
    Janet v = kv->value;
    kv->key = janet_wrap_nil();
    kv->value = janet_wrap_false();
    t->count--;
    t->deleted++;
    return v;
}
static void table_rehash(JanetTable *t, int32_t cap) {
    JanetKV *old = t->data;
    int32_t oldcap = t->capacity;
    t->data = new_buckets(cap);
    t->capacity = cap;
    t->deleted = 0;
    for (int32_t i = 0; i < oldcap; i++) {
        if (janet_checktype(old[i].key, JANET_NIL)) continue;
        *dict_find(t->data, cap, old[i].key) = old[i];
    }
}
static int bad_key(Janet key) {
    return janet_checktype(key, JANET_NIL)
           || (janet_checktype(key, JANET_NUMBER) && isnan(janet_unwrap_number(key)));
}
void janet_table_put(JanetTable *t, Janet key, Janet value) {
    if (bad_key(key)) return;
    if (janet_checktype(value, JANET_NIL)) { janet_table_remove(t, key); return; }
    JanetKV *kv = janet_table_find(t, key);
    if (kv) { kv->value = value; return; }
    if (2 * (t->count + t->deleted + 1) > t->capacity)
        table_rehash(t, tablen(2 * t->count + 2));
    kv = dict_find(t->data, t->capacity, key);
    kv->key = key;
    kv->value = value;
    t->count++;
}
void janet_table_clear(JanetTable *table) {
    for (int32_t i = 0; i < table->capacity; i++) {
        table->data[i].key = janet_wrap_nil();
        table->data[i].value = janet_wrap_nil();
    }
    table->count = 0;
    table->deleted = 0;
}
void janet_table_merge_table(JanetTable *table, JanetTable *other) {
    for (int32_t i = 0; i < other->capacity; i++)
        if (!janet_checktype(other->data[i].key, JANET_NIL))
            janet_table_put(table, other->data[i].key, other->data[i].value);
}
void janet_table_merge_struct(JanetTable *table, JanetStruct other) {
    for (int32_t i = 0; i < janet_struct_capacity(other); i++)
        if (!janet_checktype(other[i].key, JANET_NIL))
            janet_table_put(table, other[i].key, other[i].value);
}
JanetTable *janet_table_clone(JanetTable *table) {
    JanetTable *t = janet_table(0);
    t->count = table->count;
    t->deleted = table->deleted;
    t->capacity = table->capacity;
    t->proto = table->proto;
    t->data = new_buckets(t->capacity);
    memcpy(t->data, table->data, sizeof(JanetKV) * (size_t) t->capacity);
    return t;
}

#undef janet_struct_head
JanetStructHead *janet_struct_head(JanetStruct st) {
    return (JanetStructHead *)((char *) st - offsetof(JanetStructHead, data));
}
#define janet_struct_head(t) ((JanetStructHead *)((char *)t - offsetof(JanetStructHead, data)))
JanetKV *janet_struct_begin(int32_t count) {
    int32_t cap = tablen(2 * count);
    JanetStructHead *head = (JanetStructHead *) jc_alloc(sizeof(JanetStructHead) + sizeof(JanetKV) * (size_t) cap);
    head->gc.flags = 0;
    head->length = count;
    head->hash = 0; /* until janet_struct_end: how many entries it has */
    head->capacity = cap;
    head->proto = NULL;
    JanetKV *st = (JanetKV *) head->data;
    for (int32_t i = 0; i < cap; i++) { st[i].key = janet_wrap_nil(); st[i].value = janet_wrap_nil(); }
    return st;
}
/* Robin Hood probing, as struct.c: equal structs have equal buckets. */
void janet_struct_put(JanetKV *st, Janet key, Janet value) {
    JanetStructHead *head = janet_struct_head(st);
    if (bad_key(key) || janet_checktype(value, JANET_NIL) || head->hash == head->length) return;
    uint32_t mask = (uint32_t)(head->capacity - 1), dist = 0;
    int32_t hash = janet_hash(key);
    for (uint32_t i = (uint32_t) hash & mask;; i = (i + 1) & mask, dist++) {
        JanetKV *kv = st + i;
        if (janet_checktype(kv->key, JANET_NIL)) {
            kv->key = key;
            kv->value = value;
            head->hash++;
            return;
        }
        int32_t otherhash = janet_hash(kv->key);
        uint32_t otherdist = (i - (uint32_t) otherhash) & mask;
        if (dist == otherdist && hash == otherhash && janet_equals(key, kv->key)) {
            kv->value = value;
            return;
        }
        if (dist > otherdist || (dist == otherdist && hash > otherhash)) {
            JanetKV other = *kv;
            kv->key = key;
            kv->value = value;
            key = other.key;
            value = other.value;
            dist = otherdist;
            hash = otherhash;
        }
    }
}
JanetStruct janet_struct_end(JanetKV *st) {
    JanetStructHead *head = janet_struct_head(st);
    if (head->hash != head->length) {
        JanetKV *all = janet_struct_begin(head->hash);
        for (int32_t i = 0; i < head->capacity; i++) janet_struct_put(all, st[i].key, st[i].value);
        janet_struct_head(all)->proto = head->proto;
        st = all;
        head = janet_struct_head(st);
    }
    head->hash = hash_array((const Janet *) st, 2 * head->capacity);
    if (head->proto) head->hash = (int32_t)((uint32_t) head->hash + 2654435761u * (uint32_t) janet_struct_hash(head->proto));
    return st;
}
const JanetKV *janet_struct_find(JanetStruct st, Janet key) {
    JanetKV *kv = dict_find((JanetKV *) st, janet_struct_capacity(st), key);
    return find_live(kv) ? kv : NULL;
}
Janet janet_struct_rawget(JanetStruct st, Janet key) {
    const JanetKV *kv = janet_struct_find(st, key);
    return kv ? kv->value : janet_wrap_nil();
}
Janet janet_struct_get_ex(JanetStruct st, Janet key, JanetStruct *which) {
    for (int depth = 0; st && depth < 200; st = janet_struct_head(st)->proto, depth++) {
        const JanetKV *kv = janet_struct_find(st, key);
        if (kv) { if (which) *which = st; return kv->value; }
    }
    return janet_wrap_nil();
}
Janet janet_struct_get(JanetStruct st, Janet key) { return janet_struct_get_ex(st, key, NULL); }
JanetTable *janet_struct_to_table(JanetStruct st) {
    JanetTable *t = janet_table(janet_struct_length(st));
    janet_table_merge_struct(t, st);
    return t;
}
JanetStruct janet_table_to_struct(JanetTable *t) {
    JanetKV *st = janet_struct_begin(t->count);
    for (int32_t i = 0; i < t->capacity; i++)
        if (!janet_checktype(t->data[i].key, JANET_NIL)) janet_struct_put(st, t->data[i].key, t->data[i].value);
    return janet_struct_end(st);
}

int janet_dictionary_view(Janet tab, const JanetKV **data, int32_t *len, int32_t *cap) {
    if (janet_checktype(tab, JANET_TABLE)) {
        JanetTable *t = janet_unwrap_table(tab);
        *data = t->data; *len = t->count; *cap = t->capacity;
        return 1;
    }
    if (janet_checktype(tab, JANET_STRUCT)) {
        JanetStruct st = janet_unwrap_struct(tab);
        *data = st; *len = janet_struct_length(st); *cap = janet_struct_capacity(st);
        return 1;
    }
    return 0;
}
Janet janet_dictionary_get(const JanetKV *data, int32_t cap, Janet key) {
    JanetKV *kv = dict_find((JanetKV *) data, cap, key);
    return find_live(kv) ? kv->value : janet_wrap_nil();
}
const JanetKV *janet_dictionary_next(const JanetKV *kvs, int32_t cap, const JanetKV *kv) {
    const JanetKV *end = kvs + cap;
    kv = kv ? kv + 1 : kvs;
    for (; kv < end; kv++) if (!janet_checktype(kv->key, JANET_NIL)) return kv;
    return NULL;
}
JanetDictView janet_getdictionary(const Janet *argv, int32_t n) {
    JanetDictView view;
    if (!janet_dictionary_view(argv[n], &view.kvs, &view.len, &view.cap))
        janet_panic_type(argv[n], n, JANET_TFLAG_DICTIONARY);
    return view;
}

/* ---- calling back into the program (janet_call, janet_pcall) ------------------------
 * A Janet function the program passes to C is a JanetFunction stand-in in the call arena:
 * def is NULL and the word after the struct holds an id the Chez side maps to its procedure
 * for the rest of the outermost call. janet_call runs the procedure through a Chez
 * foreign-callable (set with jc_set_callback), which converts the arguments, catches any error
 * and returns, so a panic is raised here, in C, after the Chez frames are gone. */
typedef int (*JcCallback)(int64_t id, int32_t argc, const Janet *argv, Janet *out);
static JcCallback chez_call = NULL;
void jc_set_callback(void *f) { chez_call = (JcCallback) f; }
uint64_t jc_wrap_function(int64_t id) {
    char *block = (char *) jc_alloc(sizeof(int64_t) + sizeof(JanetFunction));
    memcpy(block, &id, sizeof id);
    JanetFunction *fn = (JanetFunction *)(block + sizeof(int64_t));
    fn->gc.flags = 0;
    fn->gc.data.next = NULL;
    fn->def = NULL;
    return janet_wrap_function(fn).u64;
}
static int64_t function_id(JanetFunction *fn) {
    int64_t id;
    memcpy(&id, (char *) fn - sizeof(int64_t), sizeof id);
    return id;
}
int64_t jc_function_id(uint64_t v) { Janet x; x.u64 = v; return function_id(janet_unwrap_function(x)); }
static int run_callback(JanetFunction *fun, int32_t argc, const Janet *argv, Janet *out) {
    if (!chez_call || !call_depth) janet_panic("janetc-cmod: janet_call outside a native call");
    return chez_call(function_id(fun), argc, argv, out);
}
Janet janet_call(JanetFunction *fun, int32_t argc, const Janet *argv) {
    Janet out;
    if (run_callback(fun, argc, argv, &out)) janet_panicv(out);
    return out;
}
JanetSignal janet_pcall(JanetFunction *fun, int32_t argc, const Janet *argv, Janet *out, JanetFiber **f) {
    if (f) *f = NULL;
    return run_callback(fun, argc, argv, out) ? JANET_SIGNAL_ERROR : JANET_SIGNAL_OK;
}
JanetFunction *janet_getfunction(const Janet *argv, int32_t n) {
    if (!janet_checktype(argv[n], JANET_FUNCTION)) janet_panic_type(argv[n], n, JANET_TFLAG_FUNCTION);
    return janet_unwrap_function(argv[n]);
}
JanetFunction *janet_optfunction(const Janet *argv, int32_t argc, int32_t n, JanetFunction *dflt) {
    if (n >= argc || janet_checktype(argv[n], JANET_NIL)) return dflt;
    return janet_getfunction(argv, n);
}

/* ---- abstract values (gc.c) ------------------------------------------------------------
 * Each lives in its own malloc block, outside the call arena. One made during a call that the
 * Chez side never sees (not returned, not stored in a returned or passed-in container) is
 * finalized (type->gc) and freed when the call ends. One that reaches Chez is owned by a Chez
 * wrapper object: it is finalized and freed after the wrapper becomes garbage, so a module may
 * keep pointers to it only while the program holds the value. */
typedef struct AbsBox { struct AbsBox *next; int claimed; JanetAbstractHead head; } AbsBox;
static AbsBox *pending_abstracts = NULL;
#define ABSBOX(p) ((AbsBox *)((char *) janet_abstract_head(p) - offsetof(AbsBox, head)))

void *janet_abstract_begin(const JanetAbstractType *type, size_t size) {
    AbsBox *box = (AbsBox *) calloc(1, sizeof(AbsBox) + size);
    if (!box) { JANET_OUT_OF_MEMORY; }
    box->head.type = type;
    box->head.size = size;
    box->claimed = !call_depth; /* made by _janet_init: kept for the process */
    if (call_depth) { box->next = pending_abstracts; pending_abstracts = box; }
    return (void *) box->head.data;
}
JanetAbstract janet_abstract_end(void *x) { return (JanetAbstract) x; }
JanetAbstract janet_abstract(const JanetAbstractType *type, size_t size) {
    return janet_abstract_end(janet_abstract_begin(type, size));
}
#undef janet_abstract_head
JanetAbstractHead *janet_abstract_head(const void *abstract) {
    return (JanetAbstractHead *)((char *) abstract - offsetof(JanetAbstractHead, data));
}
#define janet_abstract_head(u) ((JanetAbstractHead *)((char *)u - offsetof(JanetAbstractHead, data)))
JanetAbstract janet_checkabstract(Janet x, const JanetAbstractType *at) {
    if (!janet_checktype(x, JANET_ABSTRACT)) return NULL;
    void *p = janet_unwrap_abstract(x);
    return janet_abstract_type(p) == at ? p : NULL;
}
void *janet_getabstract(const Janet *argv, int32_t n, const JanetAbstractType *at) {
    void *p = janet_checkabstract(argv[n], at);
    if (!p) janet_panicf("bad slot #%d, expected %s, got %v", n, at->name, argv[n]);
    return p;
}
static void abstract_free(AbsBox *box) {
    const JanetAbstractType *t = box->head.type;
    if (t->gc) t->gc((void *) box->head.data, box->head.size);
    free(box);
}
/* The Chez side took ownership of p; returns its type name. */
const char *jc_abstract_claim(void *p) {
    ABSBOX(p)->claimed = 1;
    return janet_abstract_type(p)->name;
}
void jc_abstract_free(void *p) { abstract_free(ABSBOX(p)); }
static void sweep_abstracts(void) {
    AbsBox *b = pending_abstracts;
    pending_abstracts = NULL;
    while (b) {
        AbsBox *n = b->next;
        if (!b->claimed) abstract_free(b);
        b = n;
    }
}

/* ---- container access for lib/janet/cmod.sls ------------------------------------------ */
static Janet unbox(uint64_t v) { Janet x; x.u64 = v; return x; }
uint64_t jc_array_new(int32_t n) {
    JanetArray *a = janet_array(n);
    for (int32_t i = 0; i < n; i++) a->data[i] = janet_wrap_nil();
    a->count = n;
    return janet_wrap_array(a).u64;
}
void *jc_array_data(uint64_t v) { return janet_unwrap_array(unbox(v))->data; }
int32_t jc_array_count(uint64_t v) { return janet_unwrap_array(unbox(v))->count; }
uint64_t jc_buffer_new(const uint8_t *bytes, int32_t n) {
    JanetBuffer *b = janet_buffer(n);
    janet_buffer_push_bytes(b, bytes, n);
    return janet_wrap_buffer(b).u64;
}
int32_t jc_buffer_count(uint64_t v) { return janet_unwrap_buffer(unbox(v))->count; }
void jc_buffer_copy(uint64_t v, uint8_t *dst) {
    JanetBuffer *b = janet_unwrap_buffer(unbox(v));
    memcpy(dst, b->data, (size_t) b->count);
}
uint64_t jc_table_new(int32_t n) { return janet_wrap_table(janet_table(n)).u64; }
void jc_table_put(uint64_t t, uint64_t k, uint64_t v) { janet_table_put(janet_unwrap_table(unbox(t)), unbox(k), unbox(v)); }
JanetKV *jc_struct_begin(int32_t n) { return janet_struct_begin(n); }
void jc_struct_put(JanetKV *st, uint64_t k, uint64_t v) { janet_struct_put(st, unbox(k), unbox(v)); }
uint64_t jc_struct_wrap(JanetKV *st) { return janet_wrap_struct(st).u64; }
void jc_struct_end(JanetKV *st) { janet_struct_end(st); }
/* Buckets of a table or struct: capacity, then key/value of bucket i (nil key: empty). */
int32_t jc_dict_cap(uint64_t v) {
    const JanetKV *d; int32_t len, cap;
    return janet_dictionary_view(unbox(v), &d, &len, &cap) ? cap : 0;
}
uint64_t jc_dict_key(uint64_t v, int32_t i) {
    const JanetKV *d; int32_t len, cap;
    janet_dictionary_view(unbox(v), &d, &len, &cap);
    return d[i].key.u64;
}
uint64_t jc_dict_value(uint64_t v, int32_t i) {
    const JanetKV *d; int32_t len, cap;
    janet_dictionary_view(unbox(v), &d, &len, &cap);
    return d[i].value.u64;
}
uint64_t jc_wrap_abstract(void *p) { return janet_wrap_abstract(p).u64; }

/* ---- abstract type methods ------------------------------------------------------------ */
/* Which methods p's type defines: bit 0 get, 1 put, 2 call, 3 tostring, 4 compare, 5 length,
   6 next (the order of the Chez side's jext ops vector). */
int jc_abstract_methods(void *p) {
    const JanetAbstractType *t = janet_abstract_type(p);
    return (t->get ? 1 : 0) | (t->put ? 2 : 0) | (t->call ? 4 : 0) | (t->tostring ? 8 : 0) |
           (t->compare ? 16 : 0) | (t->length ? 32 : 0) | (t->next ? 64 : 0);
}
uint64_t jc_abstract_tag(void *p) { return (uint64_t)(uintptr_t) janet_abstract_type(p); }
/* Runs method `op` (numbered as above) of abstract p, as jc_call does a function: returns 0
   with the result in *out, 1 with the panic value, or 2 when get finds no key. Results: get,
   call and next give a value, tostring a string, compare and length a number, put nil. */
int jc_method(int op, void *p, int32_t argc, Janet *argv, Janet *out) {
    const JanetAbstractType *t = janet_abstract_type(p);
    jmp_buf buf;
    jmp_buf *saved = panic_jmp;
    int rc = 0;
    panic_jmp = &buf;
    if (setjmp(buf)) { panic_jmp = saved; *out = panic_value; return 1; }
    switch (op) {
        case 0: if (!t->get(p, argv[0], out)) { *out = janet_wrap_nil(); rc = 2; } break;
        case 1: t->put(p, argv[0], argv[1]); *out = janet_wrap_nil(); break;
        case 2: *out = t->call(p, argc, argv); break;
        case 3: {
            JanetBuffer *b = janet_buffer(16);
            t->tostring(p, b);
            *out = janet_wrap_string(janet_string(b->data, b->count));
            break;
        }
        case 4: {
            int c = t->compare(p, janet_unwrap_abstract(argv[0]));
            *out = janet_wrap_number(c < 0 ? -1 : c > 0 ? 1 : 0);
            break;
        }
        case 5: *out = janet_wrap_number((double) t->length(p, janet_abstract_size(p))); break;
        case 6: *out = t->next(p, argv[0]); break;
        default: *out = janet_wrap_nil(); break;
    }
    panic_jmp = saved;
    return rc;
}

/* ---- prototypes, and refilling C copies after a callback ------------------------------ */
uint64_t jc_table_proto(uint64_t v) {
    JanetTable *p = janet_unwrap_table(unbox(v))->proto;
    return p ? janet_wrap_table(p).u64 : janet_wrap_nil().u64;
}
void jc_table_set_proto(uint64_t v, uint64_t p) {
    janet_unwrap_table(unbox(v))->proto = janet_checktype(unbox(p), JANET_TABLE) ? janet_unwrap_table(unbox(p)) : NULL;
}
uint64_t jc_struct_proto(uint64_t v) {
    JanetStruct p = janet_struct_head(janet_unwrap_struct(unbox(v)))->proto;
    return p ? janet_wrap_struct(p).u64 : janet_wrap_nil().u64;
}
void jc_struct_set_proto(JanetKV *st, uint64_t p) {
    janet_struct_head(st)->proto = janet_checktype(unbox(p), JANET_STRUCT) ? janet_unwrap_struct(unbox(p)) : NULL;
}
void jc_array_reset(uint64_t v) { janet_unwrap_array(unbox(v))->count = 0; }
void jc_array_push(uint64_t v, uint64_t x) { janet_array_push(janet_unwrap_array(unbox(v)), unbox(x)); }
/* Sets bucket i of an empty or partly filled table as another has it (a nil key and false: a removed entry). */
void jc_table_set(uint64_t v, int32_t i, uint64_t k, uint64_t x) {
    JanetTable *t = janet_unwrap_table(unbox(v));
    JanetKV *kv = t->data + i;
    kv->key = unbox(k);
    kv->value = unbox(x);
    if (!janet_checktype(kv->key, JANET_NIL)) t->count++;
    else if (!janet_checktype(kv->value, JANET_NIL)) t->deleted++;
}
/* Empties a table and gives it the capacity janet_table(n) has. */
void jc_table_reset(uint64_t v, int32_t n) { janet_table_init(janet_unwrap_table(unbox(v)), n); }
void jc_buffer_set(uint64_t v, const uint8_t *bytes, int32_t n) {
    JanetBuffer *b = janet_unwrap_buffer(unbox(v));
    b->count = 0;
    janet_buffer_push_bytes(b, bytes, n);
}
