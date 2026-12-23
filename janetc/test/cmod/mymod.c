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
/* Its methods: (get c :value), (c :inc) and (:add c n) through get, (put c :value n),
   (c n) adds n, (string c), compare by count, (length c) is the count, next walks :value. */
static Janet counter_inc(int32_t argc, Janet *argv);
static Janet counter_add(int32_t argc, Janet *argv);
static int counter_get(void *p, Janet key, Janet *out) {
    if (janet_keyeq(key, "value")) { *out = janet_wrap_number((double) *(int64_t *) p); return 1; }
    if (janet_keyeq(key, "inc")) { *out = janet_wrap_cfunction(counter_inc); return 1; }
    if (janet_keyeq(key, "add")) { *out = janet_wrap_cfunction(counter_add); return 1; }
    if (janet_keyeq(key, "boom")) janet_panic("counter get panicked");
    return 0;
}
static void counter_put(void *p, Janet key, Janet value) {
    if (!janet_keyeq(key, "value")) janet_panicf("cannot set %v on a counter", key);
    *(int64_t *) p = (int64_t) janet_unwrap_number(value);
}
static void counter_tostring(void *p, JanetBuffer *b) {
    char tmp[32];
    snprintf(tmp, sizeof tmp, "count=%lld", (long long) *(int64_t *) p);
    janet_buffer_push_cstring(b, tmp);
}
static int counter_compare(void *a, void *b) {
    int64_t x = *(int64_t *) a, y = *(int64_t *) b;
    return x < y ? -1 : x > y;
}
static Janet counter_next(void *p, Janet key) {
    (void) p;
    return janet_checktype(key, JANET_NIL) ? janet_ckeywordv("value") : janet_wrap_nil();
}
static Janet counter_call(void *p, int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    *(int64_t *) p += janet_getinteger(argv, 0);
    return janet_wrap_number((double) *(int64_t *) p);
}
static size_t counter_length(void *p, size_t len) { (void) len; return (size_t) *(int64_t *) p; }
static const JanetAbstractType counter_type = {
    "mymod/counter", counter_gc, NULL, counter_get, counter_put, NULL, NULL, counter_tostring,
    counter_compare, NULL, counter_next, counter_call, counter_length, JANET_ATEND_LENGTH
};
/* A type with no methods at all. */
static const JanetAbstractType plain_type = { "mymod/plain", JANET_ATEND_NAME };
static Janet plain_new(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    return janet_wrap_abstract(janet_abstract(&plain_type, 1));
}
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
static Janet counter_add(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    int64_t *c = (int64_t *) janet_getabstract(argv, 0, &counter_type);
    *c += janet_getinteger(argv, 1);
    return argv[0];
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

/* ---- calling back into Janet ---- */
/* (call-fn f & args) is janet_call. */
static Janet call_fn(int32_t argc, Janet *argv) {
    janet_arity(argc, 1, -1);
    return janet_call(janet_getfunction(argv, 0), argc - 1, argv + 1);
}
/* (pcall-fn f x) is janet_pcall: [:ok result] or [:error value]. */
static Janet pcall_fn(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    Janet out;
    JanetFiber *fiber = NULL;
    JanetSignal sig = janet_pcall(janet_getfunction(argv, 0), 1, argv + 1, &out, &fiber);
    Janet *t = janet_tuple_begin(2);
    t[0] = janet_ckeywordv(sig == JANET_SIGNAL_OK ? "ok" : "error");
    t[1] = out;
    return janet_wrap_tuple(janet_tuple_end(t));
}
/* (map-in-place f arr): arr[i] = (f arr[i]) for each i, reading arr's count each step, so
   the callback's own changes to arr are seen; returns the number of calls. */
static Janet map_in_place(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    JanetFunction *f = janet_getfunction(argv, 0);
    JanetArray *a = janet_getarray(argv, 1);
    int32_t calls = 0;
    for (int32_t i = 0; i < a->count; i++, calls++) {
        Janet r = janet_call(f, 1, &a->data[i]); /* the call may move a->data */
        a->data[i] = r;
    }
    return janet_wrap_integer(calls);
}
/* (sum-with f n) sums (f i) for i below n, through a callback that may itself call C. */
static Janet sum_with(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    JanetFunction *f = janet_getfunction(argv, 0);
    int32_t n = janet_getinteger(argv, 1);
    double s = 0;
    for (int32_t i = 0; i < n; i++) {
        Janet x = janet_wrap_integer(i);
        s += janet_getnumber((Janet[]){janet_call(f, 1, &x)}, 0);
    }
    return janet_wrap_number(s);
}
/* (fn-same f) returns f itself: it converts back to the same Janet function. */
static Janet fn_same(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    janet_getfunction(argv, 0);
    return argv[0];
}

/* ---- prototypes ---- */
/* (proto-get t k) is janet_table_get, which follows prototypes; (struct-proto-get s k) too. */
static Janet proto_get(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    return janet_table_get(janet_gettable(argv, 0), argv[1]);
}
static Janet struct_proto_get(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    return janet_struct_get(janet_getstruct(argv, 0), argv[1]);
}
/* (set-proto t p) sets t's prototype (nil clears it). */
static Janet set_proto(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    JanetTable *t = janet_gettable(argv, 0);
    t->proto = janet_checktype(argv[1], JANET_NIL) ? NULL : janet_gettable(argv, 1);
    return argv[0];
}
/* (make-child) -> a table @{:own 1} whose prototype is @{:inherited 2}, and a struct
   {:x 1} whose prototype is {:y 2}, as [table struct]. */
static Janet make_child(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    JanetTable *parent = janet_table(1), *child = janet_table(1);
    janet_table_put(parent, janet_ckeywordv("inherited"), janet_wrap_integer(2));
    janet_table_put(child, janet_ckeywordv("own"), janet_wrap_integer(1));
    child->proto = parent;
    JanetKV *ps = janet_struct_begin(1);
    janet_struct_put(ps, janet_ckeywordv("y"), janet_wrap_integer(2));
    JanetKV *cs = janet_struct_begin(1);
    janet_struct_put(cs, janet_ckeywordv("x"), janet_wrap_integer(1));
    janet_struct_head(cs)->proto = janet_struct_end(ps);
    Janet *t = janet_tuple_begin(2);
    t[0] = janet_wrap_table(child);
    t[1] = janet_wrap_struct(janet_struct_end(cs));
    return janet_wrap_tuple(janet_tuple_end(t));
}

/* (dict-list d) -> @[k v ...] in the order of d's buckets as C sees them. */
static Janet dict_list(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    JanetDictView d = janet_getdictionary(argv, 0);
    JanetArray *a = janet_array(2 * d.len);
    for (const JanetKV *kv = janet_dictionary_next(d.kvs, d.cap, NULL); kv; kv = janet_dictionary_next(d.kvs, d.cap, kv)) {
        janet_array_push(a, kv->key);
        janet_array_push(a, kv->value);
    }
    return janet_wrap_array(a);
}
/* (dict-puts t kvs) puts each pair of kvs in t (nil removes); returns [clone struct] of t. */
static Janet dict_puts(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    JanetTable *t = janet_gettable(argv, 0);
    JanetView v = janet_getindexed(argv, 1);
    for (int32_t i = 0; i + 1 < v.len; i += 2) janet_table_put(t, v.items[i], v.items[i + 1]);
    Janet pair[2];
    pair[0] = janet_wrap_table(janet_table_clone(t));
    pair[1] = janet_wrap_struct(janet_table_to_struct(t));
    return janet_wrap_tuple(janet_tuple_n(pair, 2));
}
/* (dict-struct kvs) builds a struct for more pairs than it may get. */
static Janet dict_struct(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    JanetView v = janet_getindexed(argv, 0);
    JanetKV *st = janet_struct_begin(v.len / 2);
    for (int32_t i = 0; i + 1 < v.len; i += 2) janet_struct_put(st, v.items[i], v.items[i + 1]);
    return janet_wrap_struct(janet_struct_end(st));
}
static Janet chash(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    return janet_wrap_integer(janet_hash(argv[0]));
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
    {"plain-new", plain_new, NULL},
    {"call-fn", call_fn, NULL},
    {"pcall-fn", pcall_fn, NULL},
    {"map-in-place", map_in_place, NULL},
    {"sum-with", sum_with, NULL},
    {"fn-same", fn_same, NULL},
    {"proto-get", proto_get, NULL},
    {"struct-proto-get", struct_proto_get, NULL},
    {"set-proto", set_proto, NULL},
    {"make-child", make_child, NULL},
    {"dict-list", dict_list, NULL},
    {"dict-puts", dict_puts, NULL},
    {"dict-struct", dict_struct, NULL},
    {"hash", chash, NULL},
    {NULL, NULL, NULL}
};

JANET_MODULE_ENTRY(JanetTable *env) {
    janet_cfuns(env, "mymod", cfuns);
    janet_def(env, "answer", janet_wrap_integer(42), "The answer.");
    janet_def(env, "version", janet_cstringv("1.0"), NULL);
}
