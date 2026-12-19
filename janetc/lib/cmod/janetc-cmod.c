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
 * strings and tuples the function builds) live in an arena freed by jc_release once the
 * Chez side has copied the result, so a module must not keep a Janet value across calls.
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
static int in_call = 0;

static void *jc_alloc(size_t n) {
    Block *b = (Block *) malloc(sizeof(Block) + n + 16);
    if (!b) { JANET_OUT_OF_MEMORY; }
    if (in_call) { b->next = arena; arena = b; } else b->next = NULL;
    return (void *)(b + 1);
}

void jc_release(void) {
    while (arena) { Block *n = arena->next; free(arena); arena = n; }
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
static int32_t hash_bytes(const uint8_t *s, int32_t len) {
    uint32_t h = 5381;
    for (int32_t i = 0; i < len; i++) h = (h << 5) + h + s[i];
    return (int32_t) h;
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

JanetTuple janet_tuple_end(Janet *tuple) { return tuple; }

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
    if (!janet_checktype(x, JANET_TUPLE)) janet_panic_type(x, n, JANET_TFLAG_INDEXED);
    view.items = janet_unwrap_tuple(x);
    view.len = janet_tuple_length(view.items);
    return view;
}
JanetByteView janet_getbytes(const Janet *argv, int32_t n) {
    Janet x = argv[n];
    JanetByteView view;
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
   stores the panic value. Call jc_release once the result has been read. */
int jc_call(JanetCFunction f, int32_t argc, Janet *argv, Janet *out) {
    jmp_buf buf;
    jmp_buf *saved = panic_jmp;
    panic_jmp = &buf;
    if (setjmp(buf)) { panic_jmp = saved; *out = panic_value; return 1; }
    *out = f(argc, argv);
    panic_jmp = saved;
    return 0;
}

/* Arguments are built in the call arena. */
void jc_begin(void) { in_call = 1; }
void jc_end(void) { in_call = 0; jc_release(); }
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
