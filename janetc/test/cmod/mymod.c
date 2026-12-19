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

static const JanetReg cfuns[] = {
    {"add", add, "(mymod/add a b)\n\nSum."},
    {"times", times, NULL},
    {"greet", greet, NULL},
    {"kw", kw, NULL},
    {"stats", stats, NULL},
    {"describe", describe, NULL},
    {"fail", fail, NULL},
    {NULL, NULL, NULL}
};

JANET_MODULE_ENTRY(JanetTable *env) {
    janet_cfuns(env, "mymod", cfuns);
    janet_def(env, "answer", janet_wrap_integer(42), "The answer.");
    janet_def(env, "version", janet_cstringv("1.0"), NULL);
}
