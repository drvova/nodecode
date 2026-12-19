/* A small native module built against janet.h, as `cc -shared -fPIC mymod.c -o mymod.so`. */
#include <janet.h>

static Janet add(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    return janet_wrap_number(janet_getnumber(argv, 0) + janet_getnumber(argv, 1));
}

static Janet times(int32_t argc, Janet *argv) {
    janet_arity(argc, 1, 2);
    int32_t a = janet_getinteger(argv, 0);
    int32_t b = janet_optinteger(argv, argc, 1, 10);
    return janet_wrap_integer(a * b);
}

static Janet greet(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    const char *who = janet_getcstring(argv, 0);
    uint8_t *s = janet_string_begin((int32_t) strlen(who) + 7);
    memcpy(s, "hello, ", 7);
    memcpy(s + 7, who, strlen(who));
    return janet_wrap_string(janet_string_end(s));
}

static Janet kw(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    JanetByteView name = janet_getbytes(argv, 0);
    return janet_keywordv(name.bytes, name.len);
}

/* (stats tuple) -> [count sum :ok] */
static Janet stats(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    JanetView v = janet_getindexed(argv, 0);
    double sum = 0;
    for (int32_t i = 0; i < v.len; i++) {
        if (!janet_checktype(v.items[i], JANET_NUMBER))
            janet_panicf("item %d is %v, not a number", i, v.items[i]);
        sum += janet_unwrap_number(v.items[i]);
    }
    Janet *t = janet_tuple_begin(3);
    t[0] = janet_wrap_integer(v.len);
    t[1] = janet_wrap_number(sum);
    t[2] = janet_ckeywordv("ok");
    return janet_wrap_tuple(janet_tuple_end(t));
}

static Janet describe(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    if (janet_checktype(argv[0], JANET_NIL)) return janet_cstringv("nil!");
    if (janet_keyeq(argv[0], "yes")) return janet_wrap_true();
    if (janet_checktype(argv[0], JANET_SYMBOL)) return janet_wrap_symbol(janet_getsymbol(argv, 0));
    return janet_wrap_boolean(janet_truthy(argv[0]));
}

static Janet fail(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    janet_panic("failed on purpose");
}


/* ---- containers ---- */
/* (push-all arr x ...) pushes onto arr in place and returns it. */
static Janet push_all(int32_t argc, Janet *argv) {
    janet_arity(argc, 1, -1);
    JanetArray *a = janet_getarray(argv, 0);
    for (int32_t i = 1; i < argc; i++) janet_array_push(a, argv[i]);
    return argv[0];
}
/* (buf-fill buf str) appends str, "!", a u16 and a u32 (little-endian) to buf; returns nil. */
static Janet buf_fill(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    JanetBuffer *b = janet_getbuffer(argv, 0);
    janet_buffer_push_string(b, janet_getstring(argv, 1));
    janet_buffer_push_cstring(b, "!");
    janet_buffer_push_u8(b, 'A');
    janet_buffer_push_u16(b, 0x4342);
    janet_buffer_push_u32(b, 0x47464544);
    janet_buffer_push_bytes(b, (const uint8_t *) "\0z", 2);
    return janet_wrap_nil();
}
/* (tbl-swap t k v) puts v under k and returns the old value. */
static Janet tbl_swap(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 3);
    JanetTable *t = janet_gettable(argv, 0);
    Janet old = janet_table_get(t, argv[1]);
    janet_table_put(t, argv[1], argv[2]);
    return old;
}
static Janet st_get(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    return janet_struct_get(janet_getstruct(argv, 0), argv[1]);
}
/* (build n) -> {:squares @[...] :index @{i "i"} :bytes @"..." :n n} */
static Janet build(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    int32_t n = janet_getnat(argv, 0);
    JanetArray *a = janet_array(0);
    JanetTable *t = janet_table(0);
    JanetBuffer *b = janet_buffer(0);
    for (int32_t i = 0; i < n; i++) {
        char tmp[16];
        snprintf(tmp, sizeof tmp, "%d", i);
        janet_array_push(a, janet_wrap_integer(i * i));
        janet_table_put(t, janet_wrap_integer(i), janet_cstringv(tmp));
        janet_buffer_push_u8(b, (uint8_t)('a' + i));
    }
    janet_table_put(t, janet_wrap_integer(0), janet_wrap_nil()); /* removes key 0 */
    JanetKV *st = janet_struct_begin(4);
    janet_struct_put(st, janet_ckeywordv("squares"), janet_wrap_array(a));
    janet_struct_put(st, janet_ckeywordv("index"), janet_wrap_table(t));
    janet_struct_put(st, janet_ckeywordv("bytes"), janet_wrap_buffer(b));
    janet_struct_put(st, janet_ckeywordv("n"), janet_wrap_integer(n));
    return janet_wrap_struct(janet_struct_end(st));
}
/* (total xs) sums an array or tuple through janet_getindexed; (keys-sum dict) sums values. */
static Janet total(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    JanetView v = janet_getindexed(argv, 0);
    double s = 0;
    for (int32_t i = 0; i < v.len; i++) s += janet_unwrap_number(v.items[i]);
    return janet_wrap_number(s);
}
static Janet dict_sum(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    JanetDictView d = janet_getdictionary(argv, 0);
    double s = 0;
    for (const JanetKV *kv = janet_dictionary_next(d.kvs, d.cap, NULL); kv; kv = janet_dictionary_next(d.kvs, d.cap, kv))
        s += janet_unwrap_number(kv->value);
    return janet_wrap_number(s);
}
/* (same? a b) is C pointer identity. */
static Janet same(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    return janet_wrap_boolean(argv[0].u64 == argv[1].u64);
}
/* (push-fail arr) mutates, then panics: the mutation is still visible. */
static Janet push_fail(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    janet_array_push(janet_getarray(argv, 0), janet_ckeywordv("before-panic"));
    janet_panic("pushed then failed");
}

/* ---- an abstract type ---- */
static int live_counters = 0;
static int counter_gc(void *p, size_t len) { (void) p; (void) len; live_counters--; return 0; }
static const JanetAbstractType counter_type = { "mymod/counter", counter_gc, JANET_ATEND_GC };
static Janet counter_new(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    int64_t *c = (int64_t *) janet_abstract(&counter_type, sizeof(int64_t));
    *c = janet_getinteger(argv, 0);
    live_counters++;
    return janet_wrap_abstract(c);
}
static Janet counter_inc(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    int64_t *c = (int64_t *) janet_getabstract(argv, 0, &counter_type);
    return janet_wrap_number((double) ++*c);
}
static Janet counter_live(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    return janet_wrap_integer(live_counters);
}
/* A counter made and dropped inside one call is freed when the call ends. */
static Janet counter_temp(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    janet_abstract(&counter_type, sizeof(int64_t));
    live_counters++;
    return janet_wrap_integer(live_counters);
}

static const JanetReg cfuns[] = {
    {"add", add, "(mymod/add a b)\n\nSum."},
    {"times", times, NULL},
    {"greet", greet, NULL},
    {"kw", kw, NULL},
    {"stats", stats, NULL},
    {"describe", describe, NULL},
    {"fail", fail, NULL},
    {"push-all", push_all, NULL},
    {"buf-fill", buf_fill, NULL},
    {"tbl-swap", tbl_swap, NULL},
    {"st-get", st_get, NULL},
    {"build", build, NULL},
    {"total", total, NULL},
    {"dict-sum", dict_sum, NULL},
    {"same?", same, NULL},
    {"push-fail", push_fail, NULL},
    {"counter-new", counter_new, NULL},
    {"counter-inc", counter_inc, NULL},
    {"counter-live", counter_live, NULL},
    {"counter-temp", counter_temp, NULL},
    {NULL, NULL, NULL}
};

JANET_MODULE_ENTRY(JanetTable *env) {
    janet_cfuns(env, "mymod", cfuns);
    janet_def(env, "answer", janet_wrap_integer(42), "The answer.");
    janet_def(env, "version", janet_cstringv("1.0"), NULL);
}
