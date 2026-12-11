/*
 * ncsys.c -- TLS, digests and file locks for the Janet port of Nodecode.
 *
 * SPDX-License-Identifier: MIT
 *
 * Janet's core has TCP (net/) but no TLS, and every model provider speaks
 * HTTPS.  This module is deliberately I/O-free: an SSL session is bound to
 * two OpenSSL memory BIOs, so the C side only transforms bytes.  All socket
 * reads and writes stay on Janet's event loop (net/read, net/write), which
 * keeps streaming nonblocking, cancellable and subject to ev deadlines.
 *
 *   ciphertext from socket --(tls/feed)--> rbio --SSL_read--> plaintext
 *   plaintext --SSL_write--> wbio --(tls/take)--> ciphertext to socket
 *
 * The same library supplies SHA-1 (WebSocket handshakes), SHA-256 (content
 * keys for cells and the layer) and a CSPRNG (tokens).
 *
 * Discord voice needs more of it: its media is end-to-end encrypted (DAVE),
 * which is MLS (RFC 9420) over P-256, HPKE (RFC 9180), HKDF and AES-GCM, and
 * its transport is AES-256-GCM.  The primitives below are exactly those --
 * HMAC, HKDF extract/expand, AEAD seal/open, and key generation, Diffie-
 * Hellman, signing and verifying on P-256, X25519 and Ed25519 -- each a
 * thin wrapper over OpenSSL's EVP interface.  HPKE and MLS themselves are
 * Janet (cells/channel-discord/mls.janet) built on them.
 */

#if !defined(_WIN32) && !defined(__APPLE__) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif
#include <janet.h>
#include <string.h>
#include <openssl/ssl.h>
#include <openssl/err.h>
#include <openssl/evp.h>
#include <openssl/rand.h>
#include <openssl/x509v3.h>
#include <openssl/hmac.h>
#include <openssl/kdf.h>
#include <openssl/ec.h>
#include <openssl/core_names.h>
#include <openssl/param_build.h>
#ifdef _WIN32
#include <windows.h>
#include <io.h>
#include <fcntl.h>
#else
#include <fcntl.h>
#include <unistd.h>
#include <errno.h>
#endif

/* ---------------------------------------------------------------- errors */

static void tls_panic(const char *what) {
    char buf[256];
    unsigned long e = ERR_get_error();
    if (e) {
        ERR_error_string_n(e, buf, sizeof(buf));
        ERR_clear_error();
        janet_panicf("tls: %s: %s", what, buf);
    }
    janet_panicf("tls: %s", what);
}

/* --------------------------------------------------------------- context */

typedef struct { SSL_CTX *ctx; } TlsCtx;

static int ctx_gc(void *p, size_t len) {
    (void) len;
    TlsCtx *c = (TlsCtx *) p;
    if (c->ctx) SSL_CTX_free(c->ctx);
    c->ctx = NULL;
    return 0;
}

static const JanetAbstractType ctx_type = {
    "tls/context", ctx_gc, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL
};

/* (tls/context &opt cafile verify) */
static Janet cfun_context(int32_t argc, Janet *argv) {
    janet_arity(argc, 0, 2);
    TlsCtx *c = (TlsCtx *) janet_abstract(&ctx_type, sizeof(TlsCtx));
    c->ctx = SSL_CTX_new(TLS_client_method());
    if (!c->ctx) tls_panic("SSL_CTX_new");
    SSL_CTX_set_min_proto_version(c->ctx, TLS1_2_VERSION);
    int verify = argc < 2 || janet_truthy(argv[1]);
    if (verify) {
        SSL_CTX_set_verify(c->ctx, SSL_VERIFY_PEER, NULL);
        /* Honours SSL_CERT_FILE / SSL_CERT_DIR, then the build's defaults. */
        SSL_CTX_set_default_verify_paths(c->ctx);
        if (argc >= 1 && !janet_checktype(argv[0], JANET_NIL)) {
            const char *cafile = (const char *) janet_getstring(argv, 0);
            if (1 != SSL_CTX_load_verify_locations(c->ctx, cafile, NULL))
                tls_panic("could not load CA file");
        }
    } else {
        SSL_CTX_set_verify(c->ctx, SSL_VERIFY_NONE, NULL);
    }
    return janet_wrap_abstract(c);
}

/* --------------------------------------------------------------- session */

typedef struct {
    SSL *ssl;
    BIO *rbio; /* network -> ssl */
    BIO *wbio; /* ssl -> network */
    int closed;
} TlsConn;

static int conn_gc(void *p, size_t len) {
    (void) len;
    TlsConn *t = (TlsConn *) p;
    if (t->ssl) SSL_free(t->ssl); /* frees both BIOs */
    t->ssl = NULL;
    return 0;
}

static const JanetAbstractType conn_type = {
    "tls/conn", conn_gc, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL
};

static TlsConn *getconn(Janet *argv, int32_t n) {
    TlsConn *t = (TlsConn *) janet_getabstract(argv, n, &conn_type);
    if (!t->ssl) janet_panic("tls: connection freed");
    return t;
}

/* (tls/client ctx hostname) */
static Janet cfun_client(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    TlsCtx *c = (TlsCtx *) janet_getabstract(argv, 0, &ctx_type);
    const char *host = (const char *) janet_getstring(argv, 1);
    TlsConn *t = (TlsConn *) janet_abstract(&conn_type, sizeof(TlsConn));
    memset(t, 0, sizeof(*t));
    t->ssl = SSL_new(c->ctx);
    if (!t->ssl) tls_panic("SSL_new");
    t->rbio = BIO_new(BIO_s_mem());
    t->wbio = BIO_new(BIO_s_mem());
    if (!t->rbio || !t->wbio) tls_panic("BIO_new");
    BIO_set_mem_eof_return(t->rbio, -1);
    SSL_set_bio(t->ssl, t->rbio, t->wbio);
    SSL_set_connect_state(t->ssl);
    SSL_set_tlsext_host_name(t->ssl, host);
    if (SSL_get_verify_mode(t->ssl) & SSL_VERIFY_PEER) {
        X509_VERIFY_PARAM *param = SSL_get0_param(t->ssl);
        X509_VERIFY_PARAM_set_hostflags(param, X509_CHECK_FLAG_NO_PARTIAL_WILDCARDS);
        if (!X509_VERIFY_PARAM_set1_host(param, host, 0)) tls_panic("set1_host");
    }
    return janet_wrap_abstract(t);
}

static Janet step_result(TlsConn *t, int rc, const char *what) {
    int err = SSL_get_error(t->ssl, rc);
    switch (err) {
        case SSL_ERROR_WANT_READ:
        case SSL_ERROR_WANT_WRITE:
            return janet_ckeywordv("want");
        case SSL_ERROR_ZERO_RETURN:
            t->closed = 1;
            return janet_ckeywordv("closed");
        default: {
            long v = SSL_get_verify_result(t->ssl);
            if (v != X509_V_OK)
                janet_panicf("tls: %s: certificate verify failed: %s", what,
                             X509_verify_cert_error_string(v));
            tls_panic(what);
        }
    }
    return janet_wrap_nil();
}

/* (tls/handshake conn) -> :done | :want */
static Janet cfun_handshake(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    TlsConn *t = getconn(argv, 0);
    int rc = SSL_do_handshake(t->ssl);
    if (rc == 1) return janet_ckeywordv("done");
    return step_result(t, rc, "handshake");
}

/* (tls/feed conn bytes) -- ciphertext received from the socket */
static Janet cfun_feed(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    TlsConn *t = getconn(argv, 0);
    JanetByteView b = janet_getbytes(argv, 1);
    if (b.len > 0 && BIO_write(t->rbio, b.bytes, b.len) != b.len) tls_panic("BIO_write");
    return janet_wrap_nil();
}

/* (tls/eof conn) -- the peer closed the TCP stream */
static Janet cfun_eof(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    TlsConn *t = getconn(argv, 0);
    BIO_set_mem_eof_return(t->rbio, 0);
    return janet_wrap_nil();
}

/* (tls/take conn) -> buffer of ciphertext to send, or nil */
static Janet cfun_take(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    TlsConn *t = getconn(argv, 0);
    size_t pending = BIO_ctrl_pending(t->wbio);
    if (pending == 0) return janet_wrap_nil();
    JanetBuffer *buf = janet_buffer((int32_t) pending);
    int n = BIO_read(t->wbio, buf->data, (int) pending);
    if (n < 0) tls_panic("BIO_read");
    buf->count = n;
    return janet_wrap_buffer(buf);
}

/* (tls/write conn plaintext) -> bytes accepted */
static Janet cfun_write(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    TlsConn *t = getconn(argv, 0);
    JanetByteView b = janet_getbytes(argv, 1);
    if (b.len == 0) return janet_wrap_integer(0);
    int rc = SSL_write(t->ssl, b.bytes, b.len);
    if (rc > 0) return janet_wrap_integer(rc);
    Janet r = step_result(t, rc, "write");
    (void) r;
    return janet_wrap_integer(0);
}

/* (tls/read conn &opt into) -> buffer with new plaintext | :want | :closed */
static Janet cfun_read(int32_t argc, Janet *argv) {
    janet_arity(argc, 1, 2);
    TlsConn *t = getconn(argv, 0);
    JanetBuffer *out = argc > 1 ? janet_getbuffer(argv, 1) : janet_buffer(16384);
    int32_t before = out->count;
    for (;;) {
        janet_buffer_extra(out, 16384);
        int rc = SSL_read(t->ssl, out->data + out->count, 16384);
        if (rc > 0) { out->count += rc; continue; }
        if (out->count > before) return janet_wrap_buffer(out);
        int err = SSL_get_error(t->ssl, rc);
        if (err == SSL_ERROR_SYSCALL && BIO_eof(t->rbio)) {
            ERR_clear_error();
            t->closed = 1;
            return janet_ckeywordv("closed");
        }
        return step_result(t, rc, "read");
    }
}

/* (tls/close conn) -- queue close_notify; caller flushes with tls/take */
static Janet cfun_close(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    TlsConn *t = getconn(argv, 0);
    SSL_shutdown(t->ssl);
    ERR_clear_error();
    return janet_wrap_nil();
}

/* (tls/peer-verified? conn) */
static Janet cfun_verified(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    TlsConn *t = getconn(argv, 0);
    return janet_wrap_boolean(SSL_get_verify_result(t->ssl) == X509_V_OK);
}

/* (tls/peer-facts conn) -> {:version :group :subject :issuer :not-before
 * :not-after :fingerprint} or nil before a handshake.  What the connection
 * check shows of a session: names one-line (X509_NAME_oneline), times as
 * "YYYYMMDDHHMMSSZ", the fingerprint the SHA-256 of the DER certificate in
 * lowercase hex.  Read-only: nothing here touches the session's state. */
static Janet asn1_time(const ASN1_TIME *t) {
    struct tm tm;
    char buf[32];
    if (!t || !ASN1_TIME_to_tm(t, &tm)) return janet_wrap_nil();
    snprintf(buf, sizeof(buf), "%04d%02d%02d%02d%02d%02dZ", tm.tm_year + 1900, tm.tm_mon + 1,
             tm.tm_mday, tm.tm_hour, tm.tm_min, tm.tm_sec);
    return janet_cstringv(buf);
}

static Janet cfun_peer_facts(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    TlsConn *t = getconn(argv, 0);
    if (!SSL_is_init_finished(t->ssl)) return janet_wrap_nil();
    JanetTable *out = janet_table(8);
    janet_table_put(out, janet_ckeywordv("version"), janet_cstringv(SSL_get_version(t->ssl)));
#if OPENSSL_VERSION_NUMBER >= 0x30200000L
    {
        const char *group = SSL_get0_group_name(t->ssl);
        if (group) janet_table_put(out, janet_ckeywordv("group"), janet_cstringv(group));
    }
#else
    {
        int nid = SSL_get_negotiated_group(t->ssl);
        const char *group = (nid > 0 && !(nid & TLSEXT_nid_unknown)) ? OBJ_nid2sn(nid) : NULL;
        if (group) janet_table_put(out, janet_ckeywordv("group"), janet_cstringv(group));
    }
#endif
    X509 *cert = SSL_get1_peer_certificate(t->ssl);
    if (cert) {
        char name[512];
        unsigned char md[EVP_MAX_MD_SIZE];
        unsigned int n = 0;
        if (X509_NAME_oneline(X509_get_subject_name(cert), name, sizeof(name)))
            janet_table_put(out, janet_ckeywordv("subject"), janet_cstringv(name));
        if (X509_NAME_oneline(X509_get_issuer_name(cert), name, sizeof(name)))
            janet_table_put(out, janet_ckeywordv("issuer"), janet_cstringv(name));
        janet_table_put(out, janet_ckeywordv("not-before"), asn1_time(X509_get0_notBefore(cert)));
        janet_table_put(out, janet_ckeywordv("not-after"), asn1_time(X509_get0_notAfter(cert)));
        if (X509_digest(cert, EVP_sha256(), md, &n)) {
            char hex[2 * EVP_MAX_MD_SIZE + 1];
            for (unsigned int i = 0; i < n; i++) snprintf(hex + 2 * i, 3, "%02x", md[i]);
            janet_table_put(out, janet_ckeywordv("fingerprint"), janet_cstringv(hex));
        }
        X509_free(cert);
    }
    return janet_wrap_table(out);
}

/* --------------------------------------------------------------- digests */

static Janet digest(const EVP_MD *md, Janet *argv) {
    JanetByteView b = janet_getbytes(argv, 0);
    unsigned char out[EVP_MAX_MD_SIZE];
    unsigned int n = 0;
    if (!EVP_Digest(b.bytes, (size_t) b.len, out, &n, md, NULL)) tls_panic("digest");
    return janet_stringv(out, (int32_t) n);
}

static Janet cfun_sha1(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    return digest(EVP_sha1(), argv);
}

static Janet cfun_sha256(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    return digest(EVP_sha256(), argv);
}

static Janet cfun_random(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    int32_t n = janet_getinteger(argv, 0);
    if (n < 0 || n > 65536) janet_panic("tls/random: 0..65536 bytes");
    JanetBuffer *buf = janet_buffer(n);
    if (n && 1 != RAND_bytes(buf->data, n)) tls_panic("RAND_bytes");
    buf->count = n;
    return janet_wrap_buffer(buf);
}

static Janet cfun_version(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    return janet_cstringv(OpenSSL_version(OPENSSL_VERSION));
}

/* ---------------------------------------------------------------- crypto */
/*
 * Keys cross the boundary as raw octets: a P-256 private key is its 32-octet
 * scalar and a public key its 65-octet uncompressed point (what MLS and HPKE
 * put on the wire); an X25519 or Ed25519 key is its 32 raw octets.  ECDSA
 * signatures are DER, as MLS sends them; Ed25519's are R || S.
 */

static const EVP_MD *md_named(Janet *argv, int32_t n) {
    const uint8_t *name = janet_getkeyword(argv, n);
    if (!janet_cstrcmp(name, "sha256")) return EVP_sha256();
    if (!janet_cstrcmp(name, "sha384")) return EVP_sha384();
    if (!janet_cstrcmp(name, "sha512")) return EVP_sha512();
    janet_panicf("crypto: unknown digest :%s", name);
    return NULL;
}

/* (hmac md key data) -> raw MAC */
static Janet cfun_hmac(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 3);
    const EVP_MD *md = md_named(argv, 0);
    JanetByteView key = janet_getbytes(argv, 1);
    JanetByteView data = janet_getbytes(argv, 2);
    unsigned char out[EVP_MAX_MD_SIZE];
    unsigned int n = 0;
    static const unsigned char empty = 0;
    if (!HMAC(md, key.len ? key.bytes : &empty, key.len, data.len ? data.bytes : &empty,
              (size_t) data.len, out, &n))
        tls_panic("HMAC");
    return janet_stringv(out, (int32_t) n);
}

/* (hkdf-extract md salt ikm) -> PRK.  RFC 5869: HMAC(salt, ikm), an empty
 * salt standing for HashLen zeros, which HMAC pads to the same key. */
static Janet cfun_hkdf_extract(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 3);
    Janet args[3] = {argv[0], argv[1], argv[2]};
    return cfun_hmac(3, args);
}

/* (hkdf-expand md prk info length) -> OKM */
static Janet cfun_hkdf_expand(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 4);
    const EVP_MD *md = md_named(argv, 0);
    JanetByteView prk = janet_getbytes(argv, 1);
    JanetByteView info = janet_getbytes(argv, 2);
    int32_t len = janet_getinteger(argv, 3);
    if (len < 0 || len > 255 * EVP_MD_get_size(md)) janet_panic("hkdf-expand: length out of range");
    if (prk.len == 0) janet_panic("hkdf-expand: empty PRK");
    JanetBuffer *out = janet_buffer(len);
    if (len == 0) return janet_wrap_buffer(out);
    EVP_KDF *kdf = EVP_KDF_fetch(NULL, "HKDF", NULL);
    EVP_KDF_CTX *kctx = kdf ? EVP_KDF_CTX_new(kdf) : NULL;
    EVP_KDF_free(kdf);
    if (!kctx) tls_panic("HKDF");
    int mode = EVP_KDF_HKDF_MODE_EXPAND_ONLY;
    OSSL_PARAM params[5], *p = params;
    *p++ = OSSL_PARAM_construct_utf8_string(OSSL_KDF_PARAM_DIGEST, (char *) EVP_MD_get0_name(md), 0);
    *p++ = OSSL_PARAM_construct_int(OSSL_KDF_PARAM_MODE, &mode);
    *p++ = OSSL_PARAM_construct_octet_string(OSSL_KDF_PARAM_KEY, (void *) prk.bytes, (size_t) prk.len);
    if (info.len > 0)
        *p++ = OSSL_PARAM_construct_octet_string(OSSL_KDF_PARAM_INFO, (void *) info.bytes, (size_t) info.len);
    *p = OSSL_PARAM_construct_end();
    int ok = EVP_KDF_derive(kctx, out->data, (size_t) len, params);
    EVP_KDF_CTX_free(kctx);
    if (ok != 1) tls_panic("HKDF expand");
    out->count = len;
    return janet_wrap_buffer(out);
}

static const EVP_CIPHER *aead_named(Janet *argv, int32_t n, int32_t *keylen) {
    const uint8_t *name = janet_getkeyword(argv, n);
    if (!janet_cstrcmp(name, "aes-128-gcm")) { *keylen = 16; return EVP_aes_128_gcm(); }
    if (!janet_cstrcmp(name, "aes-256-gcm")) { *keylen = 32; return EVP_aes_256_gcm(); }
    if (!janet_cstrcmp(name, "chacha20-poly1305")) { *keylen = 32; return EVP_chacha20_poly1305(); }
    janet_panicf("crypto: unknown AEAD :%s", name);
    return NULL;
}

static EVP_CIPHER_CTX *aead_begin(Janet *argv, int enc, int32_t taglen) {
    int32_t keylen = 0;
    const EVP_CIPHER *cipher = aead_named(argv, 0, &keylen);
    JanetByteView key = janet_getbytes(argv, 1);
    JanetByteView nonce = janet_getbytes(argv, 2);
    if (key.len != keylen) janet_panicf("aead: the key is %d octets, not %d", key.len, keylen);
    if (nonce.len != 12) janet_panic("aead: the nonce is not 12 octets");
    if (taglen < 4 || taglen > 16) janet_panic("aead: tag length out of range");
    EVP_CIPHER_CTX *c = EVP_CIPHER_CTX_new();
    if (!c || 1 != EVP_CipherInit_ex(c, cipher, NULL, NULL, NULL, enc)) tls_panic("aead init");
    if (1 != EVP_CIPHER_CTX_ctrl(c, EVP_CTRL_AEAD_SET_IVLEN, 12, NULL) ||
        1 != EVP_CipherInit_ex(c, NULL, NULL, key.bytes, nonce.bytes, enc)) {
        EVP_CIPHER_CTX_free(c);
        tls_panic("aead key");
    }
    return c;
}

static int aead_aad(EVP_CIPHER_CTX *c, JanetByteView aad) {
    int n = 0;
    return aad.len == 0 || 1 == EVP_CipherUpdate(c, NULL, &n, aad.bytes, aad.len);
}

/* (aead-seal cipher key nonce aad plaintext &opt taglen) -> ciphertext || tag */
static Janet cfun_aead_seal(int32_t argc, Janet *argv) {
    janet_arity(argc, 5, 6);
    int32_t taglen = argc > 5 ? janet_getinteger(argv, 5) : 16;
    JanetByteView aad = janet_getbytes(argv, 3);
    JanetByteView pt = janet_getbytes(argv, 4);
    EVP_CIPHER_CTX *c = aead_begin(argv, 1, taglen);
    JanetBuffer *out = janet_buffer(pt.len + 16);
    int n = 0, m = 0;
    unsigned char tag[16];
    int ok = aead_aad(c, aad)
             && 1 == EVP_CipherUpdate(c, out->data, &n, pt.len ? pt.bytes : tag, pt.len)
             && 1 == EVP_CipherFinal_ex(c, out->data + n, &m)
             && 1 == EVP_CIPHER_CTX_ctrl(c, EVP_CTRL_AEAD_GET_TAG, 16, tag);
    EVP_CIPHER_CTX_free(c);
    if (!ok) tls_panic("aead seal");
    out->count = n + m;
    janet_buffer_push_bytes(out, tag, taglen);
    return janet_wrap_buffer(out);
}

/* (aead-open cipher key nonce aad sealed &opt taglen) -> plaintext, or nil
 * when the tag does not verify */
static Janet cfun_aead_open(int32_t argc, Janet *argv) {
    janet_arity(argc, 5, 6);
    int32_t taglen = argc > 5 ? janet_getinteger(argv, 5) : 16;
    JanetByteView aad = janet_getbytes(argv, 3);
    JanetByteView sealed = janet_getbytes(argv, 4);
    if (sealed.len < taglen) return janet_wrap_nil();
    EVP_CIPHER_CTX *c = aead_begin(argv, 0, taglen);
    int32_t ctlen = sealed.len - taglen;
    JanetBuffer *out = janet_buffer(ctlen + 16);
    int n = 0, m = 0;
    unsigned char dummy = 0;
    int ok = aead_aad(c, aad)
             && 1 == EVP_CipherUpdate(c, out->data, &n, ctlen ? sealed.bytes : &dummy, ctlen)
             && 1 == EVP_CIPHER_CTX_ctrl(c, EVP_CTRL_AEAD_SET_TAG, taglen, (void *) (sealed.bytes + ctlen))
             && 1 == EVP_CipherFinal_ex(c, out->data + n, &m);
    EVP_CIPHER_CTX_free(c);
    ERR_clear_error();
    if (!ok) return janet_wrap_nil();
    out->count = n + m;
    return janet_wrap_buffer(out);
}

typedef enum { CURVE_P256, CURVE_X25519, CURVE_ED25519 } Curve;

static Curve curve_named(Janet *argv, int32_t n) {
    const uint8_t *name = janet_getkeyword(argv, n);
    if (!janet_cstrcmp(name, "p256")) return CURVE_P256;
    if (!janet_cstrcmp(name, "x25519")) return CURVE_X25519;
    if (!janet_cstrcmp(name, "ed25519")) return CURVE_ED25519;
    janet_panicf("crypto: unknown curve :%s", name);
    return CURVE_P256;
}

static int raw_type(Curve curve) { return curve == CURVE_X25519 ? EVP_PKEY_X25519 : EVP_PKEY_ED25519; }

/* The uncompressed point of scalar PRIV on P-256, into OUT[65]. */
static int p256_point(const unsigned char *priv, unsigned char *out) {
    EC_GROUP *g = EC_GROUP_new_by_curve_name(NID_X9_62_prime256v1);
    BIGNUM *d = BN_bin2bn(priv, 32, NULL);
    EC_POINT *pt = g ? EC_POINT_new(g) : NULL;
    int ok = g && d && pt && !BN_is_zero(d) && BN_cmp(d, EC_GROUP_get0_order(g)) < 0
             && EC_POINT_mul(g, pt, d, NULL, NULL, NULL)
             && 65 == EC_POINT_point2oct(g, pt, POINT_CONVERSION_UNCOMPRESSED, out, 65, NULL);
    EC_POINT_free(pt);
    BN_clear_free(d);
    EC_GROUP_free(g);
    return ok;
}

/* A P-256 EVP_PKEY from a private scalar (and its point), or from a point
 * alone when PRIV is NULL. */
static EVP_PKEY *p256_key(const unsigned char *priv, const unsigned char *pub, size_t publen) {
    OSSL_PARAM_BLD *bld = OSSL_PARAM_BLD_new();
    BIGNUM *d = priv ? BN_bin2bn(priv, 32, NULL) : NULL;
    OSSL_PARAM *params = NULL;
    EVP_PKEY *pkey = NULL;
    EVP_PKEY_CTX *ctx = EVP_PKEY_CTX_new_from_name(NULL, "EC", NULL);
    if (bld && ctx
        && OSSL_PARAM_BLD_push_utf8_string(bld, OSSL_PKEY_PARAM_GROUP_NAME, "prime256v1", 0)
        && OSSL_PARAM_BLD_push_octet_string(bld, OSSL_PKEY_PARAM_PUB_KEY, pub, publen)
        && (!priv || (d && OSSL_PARAM_BLD_push_BN(bld, OSSL_PKEY_PARAM_PRIV_KEY, d)))
        && (params = OSSL_PARAM_BLD_to_param(bld))
        && 1 == EVP_PKEY_fromdata_init(ctx)) {
        if (1 != EVP_PKEY_fromdata(ctx, &pkey, priv ? EVP_PKEY_KEYPAIR : EVP_PKEY_PUBLIC_KEY, params))
            pkey = NULL;
    }
    OSSL_PARAM_free(params);
    OSSL_PARAM_BLD_free(bld);
    BN_clear_free(d);
    EVP_PKEY_CTX_free(ctx);
    ERR_clear_error();
    return pkey;
}

static EVP_PKEY *private_key(Curve curve, JanetByteView priv) {
    if (priv.len != 32) janet_panic("crypto: a private key is 32 octets");
    if (curve == CURVE_P256) {
        unsigned char pub[65];
        if (!p256_point(priv.bytes, pub)) janet_panic("crypto: not a P-256 private key");
        EVP_PKEY *k = p256_key(priv.bytes, pub, 65);
        if (!k) janet_panic("crypto: not a P-256 private key");
        return k;
    }
    EVP_PKEY *k = EVP_PKEY_new_raw_private_key(raw_type(curve), NULL, priv.bytes, 32);
    if (!k) tls_panic("raw private key");
    return k;
}

/* The public key, or NULL when PUB is not one on CURVE. */
static EVP_PKEY *public_key(Curve curve, JanetByteView pub) {
    if (curve == CURVE_P256) return pub.len == 65 && pub.bytes[0] == 4 ? p256_key(NULL, pub.bytes, 65) : NULL;
    if (pub.len != 32) return NULL;
    EVP_PKEY *k = EVP_PKEY_new_raw_public_key(raw_type(curve), NULL, pub.bytes, 32);
    ERR_clear_error();
    return k;
}

static Janet public_octets(Curve curve, EVP_PKEY *k) {
    if (curve == CURVE_P256) {
        unsigned char out[65];
        size_t n = 0;
        if (1 != EVP_PKEY_get_octet_string_param(k, OSSL_PKEY_PARAM_PUB_KEY, out, sizeof out, &n) || n != 65)
            tls_panic("P-256 public key");
        return janet_stringv(out, 65);
    }
    unsigned char out[32];
    size_t n = sizeof out;
    if (1 != EVP_PKEY_get_raw_public_key(k, out, &n)) tls_panic("raw public key");
    return janet_stringv(out, (int32_t) n);
}

/* (ec-generate curve) -> [private public] */
static Janet cfun_ec_generate(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    Curve curve = curve_named(argv, 0);
    unsigned char priv[32];
    if (curve == CURVE_P256) {
        EVP_PKEY *k = EVP_EC_gen("P-256");
        BIGNUM *d = NULL;
        if (!k || 1 != EVP_PKEY_get_bn_param(k, OSSL_PKEY_PARAM_PRIV_KEY, &d) || BN_bn2binpad(d, priv, 32) != 32)
            tls_panic("P-256 keygen");
        BN_clear_free(d);
        Janet pair[2] = {janet_stringv(priv, 32), public_octets(curve, k)};
        EVP_PKEY_free(k);
        OPENSSL_cleanse(priv, sizeof priv);
        return janet_wrap_tuple(janet_tuple_n(pair, 2));
    }
    if (1 != RAND_bytes(priv, 32)) tls_panic("RAND_bytes");
    JanetByteView pv = {priv, 32};
    EVP_PKEY *k = private_key(curve, pv);
    Janet pair[2] = {janet_stringv(priv, 32), public_octets(curve, k)};
    EVP_PKEY_free(k);
    OPENSSL_cleanse(priv, sizeof priv);
    return janet_wrap_tuple(janet_tuple_n(pair, 2));
}

/* (ec-public curve private) -> public */
static Janet cfun_ec_public(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    Curve curve = curve_named(argv, 0);
    EVP_PKEY *k = private_key(curve, janet_getbytes(argv, 1));
    Janet pub = public_octets(curve, k);
    EVP_PKEY_free(k);
    return pub;
}

/* (ec-dh curve private peer-public) -> the shared secret (P-256: the x
 * coordinate), or nil when the peer's key is not a point on the curve */
static Janet cfun_ec_dh(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 3);
    Curve curve = curve_named(argv, 0);
    if (curve == CURVE_ED25519) janet_panic("ec-dh: Ed25519 is a signature curve");
    EVP_PKEY *mine = private_key(curve, janet_getbytes(argv, 1));
    EVP_PKEY *peer = public_key(curve, janet_getbytes(argv, 2));
    if (!peer) { EVP_PKEY_free(mine); return janet_wrap_nil(); }
    EVP_PKEY_CTX *ctx = EVP_PKEY_CTX_new(mine, NULL);
    unsigned char out[64];
    size_t n = sizeof out;
    int ok = ctx && 1 == EVP_PKEY_derive_init(ctx) && 1 == EVP_PKEY_derive_set_peer(ctx, peer)
             && 1 == EVP_PKEY_derive(ctx, out, &n);
    EVP_PKEY_CTX_free(ctx);
    EVP_PKEY_free(peer);
    EVP_PKEY_free(mine);
    ERR_clear_error();
    if (!ok) return janet_wrap_nil();
    Janet r = janet_stringv(out, (int32_t) n);
    OPENSSL_cleanse(out, sizeof out);
    return r;
}

/* (ec-sign curve private message) -> signature (ECDSA-SHA256 in DER, or Ed25519) */
static Janet cfun_ec_sign(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 3);
    Curve curve = curve_named(argv, 0);
    if (curve == CURVE_X25519) janet_panic("ec-sign: X25519 is a key-agreement curve");
    EVP_PKEY *k = private_key(curve, janet_getbytes(argv, 1));
    JanetByteView msg = janet_getbytes(argv, 2);
    EVP_MD_CTX *m = EVP_MD_CTX_new();
    unsigned char sig[160];
    size_t n = sizeof sig;
    int ok = m && 1 == EVP_DigestSignInit(m, NULL, curve == CURVE_P256 ? EVP_sha256() : NULL, NULL, k)
             && 1 == EVP_DigestSign(m, sig, &n, msg.bytes, (size_t) msg.len);
    EVP_MD_CTX_free(m);
    EVP_PKEY_free(k);
    if (!ok) tls_panic("sign");
    return janet_stringv(sig, (int32_t) n);
}

/* (ec-verify curve public message signature) -> boolean */
static Janet cfun_ec_verify(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 4);
    Curve curve = curve_named(argv, 0);
    if (curve == CURVE_X25519) janet_panic("ec-verify: X25519 is a key-agreement curve");
    EVP_PKEY *k = public_key(curve, janet_getbytes(argv, 1));
    if (!k) return janet_wrap_false();
    JanetByteView msg = janet_getbytes(argv, 2);
    JanetByteView sig = janet_getbytes(argv, 3);
    EVP_MD_CTX *m = EVP_MD_CTX_new();
    int ok = m && 1 == EVP_DigestVerifyInit(m, NULL, curve == CURVE_P256 ? EVP_sha256() : NULL, NULL, k)
             && 1 == EVP_DigestVerify(m, sig.bytes, (size_t) sig.len, msg.bytes, (size_t) msg.len);
    EVP_MD_CTX_free(m);
    EVP_PKEY_free(k);
    ERR_clear_error();
    return janet_wrap_boolean(ok);
}


/* ----------------------------------------------------------------- locks */
/*
 * Single-owner store locks.  The operating system frees the lock when the
 * owner exits, however it exits -- the property the store's ownership
 * protocol rests on (a stale lock file never blocks a launch).
 */

typedef struct {
#ifdef _WIN32
    HANDLE h;
#else
    int fd;
#endif
    int held;
} FileLock;

static int lock_gc(void *p, size_t len) {
    (void) len;
    FileLock *l = (FileLock *) p;
    if (l->held) {
#ifdef _WIN32
        CloseHandle(l->h);
#else
        close(l->fd);
#endif
        l->held = 0;
    }
    return 0;
}

static const JanetAbstractType lock_type = {
    "ncsys/lock", lock_gc, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL
};

/* (ncsys/try-lock path) -> lock or nil when another process holds it */
static Janet cfun_try_lock(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    const char *path = (const char *) janet_getstring(argv, 0);
#ifdef _WIN32
    HANDLE h = CreateFileA(path, GENERIC_READ | GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE,
                           NULL, OPEN_ALWAYS, FILE_ATTRIBUTE_NORMAL, NULL);
    if (h == INVALID_HANDLE_VALUE) janet_panicf("lock: cannot open %s", path);
    OVERLAPPED ov;
    memset(&ov, 0, sizeof(ov));
    if (!LockFileEx(h, LOCKFILE_EXCLUSIVE_LOCK | LOCKFILE_FAIL_IMMEDIATELY, 0, 1, 0, &ov)) {
        CloseHandle(h);
        return janet_wrap_nil();
    }
    FileLock *l = (FileLock *) janet_abstract(&lock_type, sizeof(FileLock));
    l->h = h;
    l->held = 1;
#else
    int fd = open(path, O_RDWR | O_CREAT | O_CLOEXEC, 0600);
    if (fd < 0) janet_panicf("lock: cannot open %s: %s", path, strerror(errno));
    struct flock fl;
    memset(&fl, 0, sizeof(fl));
    fl.l_type = F_WRLCK;
    fl.l_whence = SEEK_SET;
    if (fcntl(fd, F_SETLK, &fl) < 0) {
        close(fd);
        return janet_wrap_nil();
    }
    FileLock *l = (FileLock *) janet_abstract(&lock_type, sizeof(FileLock));
    l->fd = fd;
    l->held = 1;
#endif
    return janet_wrap_abstract(l);
}

/* (ncsys/unlock lock) */
static Janet cfun_unlock(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    FileLock *l = (FileLock *) janet_getabstract(argv, 0, &lock_type);
    lock_gc(l, 0);
    return janet_wrap_nil();
}

/* (ncsys/lock-held? path) -> true when some process holds the lock */
static Janet cfun_lock_held(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    const char *path = (const char *) janet_getstring(argv, 0);
#ifdef _WIN32
    HANDLE h = CreateFileA(path, GENERIC_READ | GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE,
                           NULL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
    if (h == INVALID_HANDLE_VALUE) return janet_wrap_false();
    OVERLAPPED ov;
    memset(&ov, 0, sizeof(ov));
    int held = !LockFileEx(h, LOCKFILE_EXCLUSIVE_LOCK | LOCKFILE_FAIL_IMMEDIATELY, 0, 1, 0, &ov);
    if (!held) UnlockFileEx(h, 0, 1, 0, &ov);
    CloseHandle(h);
    return janet_wrap_boolean(held);
#else
    int fd = open(path, O_RDWR | O_CLOEXEC);
    if (fd < 0) return janet_wrap_false();
    struct flock fl;
    memset(&fl, 0, sizeof(fl));
    fl.l_type = F_WRLCK;
    fl.l_whence = SEEK_SET;
    int held = fcntl(fd, F_GETLK, &fl) == 0 && fl.l_type != F_UNLCK;
    close(fd);
    return janet_wrap_boolean(held);
#endif
}

static const JanetReg cfuns[] = {
    {"context", cfun_context, "(tls/context &opt cafile verify)\n\nA client TLS context. Verifies peers against the system store (and SSL_CERT_FILE) unless verify is false."},
    {"client", cfun_client, "(tls/client ctx hostname)\n\nA client session bound to memory BIOs, with SNI and hostname checks."},
    {"handshake", cfun_handshake, "(tls/handshake conn)\n\nStep the handshake: :done or :want."},
    {"feed", cfun_feed, "(tls/feed conn bytes)\n\nHand ciphertext read from the socket to the session."},
    {"eof", cfun_eof, "(tls/eof conn)\n\nThe socket reached end of stream."},
    {"take", cfun_take, "(tls/take conn)\n\nCiphertext waiting to be written to the socket, or nil."},
    {"write", cfun_write, "(tls/write conn bytes)\n\nEncrypt plaintext; returns bytes accepted."},
    {"read", cfun_read, "(tls/read conn &opt buf)\n\nDecrypted plaintext appended to buf, :want or :closed."},
    {"close", cfun_close, "(tls/close conn)\n\nQueue a close_notify."},
    {"peer-verified?", cfun_verified, "(tls/peer-verified? conn)"},
    {"peer-facts", cfun_peer_facts, "(tls/peer-facts conn)\n\nThe finished handshake's protocol version, key-exchange group and peer certificate: {:version :group :subject :issuer :not-before :not-after :fingerprint}, nil before the handshake ends."},
    {"sha1", cfun_sha1, "(tls/sha1 bytes)\n\nRaw SHA-1 digest."},
    {"sha256", cfun_sha256, "(tls/sha256 bytes)\n\nRaw SHA-256 digest."},
    {"random", cfun_random, "(tls/random n)\n\nn bytes from the CSPRNG."},
    {"openssl-version", cfun_version, "(tls/openssl-version)"},
    {"hmac", cfun_hmac, "(hmac md key data)\n\nHMAC under :sha256, :sha384 or :sha512."},
    {"hkdf-extract", cfun_hkdf_extract, "(hkdf-extract md salt ikm)\n\nRFC 5869 HKDF-Extract: the PRK."},
    {"hkdf-expand", cfun_hkdf_expand, "(hkdf-expand md prk info length)\n\nRFC 5869 HKDF-Expand: LENGTH octets."},
    {"aead-seal", cfun_aead_seal, "(aead-seal cipher key nonce aad plaintext &opt taglen)\n\n:aes-128-gcm, :aes-256-gcm or :chacha20-poly1305 under a 12-octet nonce: the ciphertext, then its tag (TAGLEN octets, 16 by default)."},
    {"aead-open", cfun_aead_open, "(aead-open cipher key nonce aad sealed &opt taglen)\n\nThe plaintext under SEALED (ciphertext then tag), or nil when the tag does not verify."},
    {"ec-generate", cfun_ec_generate, "(ec-generate curve)\n\nA fresh key pair on :p256, :x25519 or :ed25519: [private public], raw octets."},
    {"ec-public", cfun_ec_public, "(ec-public curve private)\n\nThe public key of a raw private key."},
    {"ec-dh", cfun_ec_dh, "(ec-dh curve private peer-public)\n\nDiffie-Hellman on :p256 or :x25519: the shared secret, or nil for a peer key off the curve."},
    {"ec-sign", cfun_ec_sign, "(ec-sign curve private message)\n\nECDSA-P256-SHA256 (DER) or Ed25519 over MESSAGE."},
    {"ec-verify", cfun_ec_verify, "(ec-verify curve public message signature)\n\nWhether SIGNATURE is the signer's over MESSAGE."},
    {"try-lock", cfun_try_lock, "(try-lock path)\n\nTake an exclusive OS lock on path, or nil when another process holds it."},
    {"unlock", cfun_unlock, "(unlock lock)"},
    {"lock-held?", cfun_lock_held, "(lock-held? path)\n\nWhether another process holds the lock on path."},
    {NULL, NULL, NULL}
};

JANET_MODULE_ENTRY(JanetTable *env) {
    janet_cfuns(env, "ncsys", cfuns);
}
