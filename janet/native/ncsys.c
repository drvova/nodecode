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
/* Windows headers first: wincrypt.h defines X509_NAME and its kin, which
 * OpenSSL's headers then take back. */
#ifdef _WIN32
#define COBJMACROS
#include <windows.h>
#include <wincrypt.h>
#include <winioctl.h>
#include <shellapi.h>
#include <tlhelp32.h>
#include <wincodec.h>
#include <io.h>
#include <fcntl.h>
#else
#include <fcntl.h>
#include <unistd.h>
#include <errno.h>
#include <signal.h>
#include <sys/types.h>
#include <sys/stat.h>
#endif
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

#ifdef _WIN32
/* OpenSSL's default location on Windows is a folder nobody fills: the
 * machine's roots live in its certificate store.  A context that verifies
 * takes the ROOT and CA system stores' certificates, as upstream's
 * add-windows-system-certificates (src/lib/dial.lisp) and Python's
 * ssl.load_default_certs do. */
static void add_windows_system_certificates(SSL_CTX *ctx) {
    static const wchar_t *const names[] = {L"ROOT", L"CA"};
    X509_STORE *store = SSL_CTX_get_cert_store(ctx);
    for (int i = 0; i < 2; i++) {
        HCERTSTORE system = CertOpenSystemStoreW(0, names[i]);
        if (!system) continue;
        PCCERT_CONTEXT c = NULL;
        while ((c = CertEnumCertificatesInStore(system, c)) != NULL) {
            if (!(c->dwCertEncodingType & X509_ASN_ENCODING)) continue;
            const unsigned char *der = c->pbCertEncoded;
            X509 *x = d2i_X509(NULL, &der, (long) c->cbCertEncoded);
            if (x) {
                X509_STORE_add_cert(store, x);
                X509_free(x);
            }
        }
        CertCloseStore(system, 0);
    }
    /* a certificate the store held already left an error queued */
    ERR_clear_error();
}
#endif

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
#ifdef _WIN32
        add_windows_system_certificates(c->ctx);
#endif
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

/* --------------------------------------------------------------- Windows */
/*
 * What Windows has in place of the POSIX calls the rest of the port reaches
 * through programs (stty, kill, sh, symlinks), and Janet's core does not
 * bind: the console, junctions, the directory change feed, detached and
 * successor processes, job objects, and a rename over a file.  Each is
 * upstream's own Win32 call (src/term/terminal.lisp, src/lib/os.lisp,
 * src/session/workspace-journal.lisp, tools/install/install.ps1), kept as
 * thin as the call allows: the logic around it -- the console records'
 * text, win32-input-mode, the journal's epoch -- is Janet.  Off Windows
 * every function here refuses: no caller reaches one there.
 */

#ifdef _WIN32

/* UTF-8 -> a fresh UTF-16 string, freed by the caller. */
static wchar_t *wide(const char *s) {
    int n = MultiByteToWideChar(CP_UTF8, 0, s, -1, NULL, 0);
    if (n <= 0) janet_panicf("not UTF-8: %s", s);
    wchar_t *w = (wchar_t *) janet_smalloc(sizeof(wchar_t) * (size_t) n);
    MultiByteToWideChar(CP_UTF8, 0, s, -1, w, n);
    return w;
}

/* UTF-16 (COUNT units) -> a Janet string. */
static Janet narrow(const wchar_t *w, int count) {
    int n = WideCharToMultiByte(CP_UTF8, 0, w, count, NULL, 0, NULL, NULL);
    if (n <= 0) return janet_cstringv("");
    uint8_t *out = janet_string_begin(n);
    WideCharToMultiByte(CP_UTF8, 0, w, count, (char *) out, n, NULL, NULL);
    return janet_wrap_string(janet_string_end(out));
}

static void win_panic(const char *what) {
    DWORD e = GetLastError();
    char buf[256];
    DWORD n = FormatMessageA(FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS, NULL, e,
                             0, buf, sizeof(buf), NULL);
    while (n > 0 && (buf[n - 1] == '\r' || buf[n - 1] == '\n' || buf[n - 1] == '.')) buf[--n] = 0;
    if (n) janet_panicf("%s: %s (Windows error %d)", what, buf, (int) e);
    janet_panicf("%s: Windows error %d", what, (int) e);
}

/* ---- the console: CONIN$ and CONOUT$, opened on first use ---- */

static HANDLE console_in = INVALID_HANDLE_VALUE;
static HANDLE console_out = INVALID_HANDLE_VALUE;

static HANDLE console_handle(Janet which) {
    int in = janet_keyeq(which, "in");
    if (!in && !janet_keyeq(which, "out")) janet_panicf("expected :in or :out, got %v", which);
    HANDLE *h = in ? &console_in : &console_out;
    if (*h == INVALID_HANDLE_VALUE)
        *h = CreateFileW(in ? L"CONIN$" : L"CONOUT$", GENERIC_READ | GENERIC_WRITE,
                         FILE_SHARE_READ | FILE_SHARE_WRITE, NULL, OPEN_EXISTING, 0, NULL);
    return *h;
}

/* (console-mode which) -> the mode word of CONIN$ (:in) or CONOUT$ (:out),
 * nil when this process has no console */
static Janet cfun_console_mode(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    DWORD mode = 0;
    HANDLE h = console_handle(argv[0]);
    if (h == INVALID_HANDLE_VALUE || !GetConsoleMode(h, &mode)) return janet_wrap_nil();
    return janet_wrap_number((double) mode);
}

/* (console-set-mode which mode) -> whether the console took it */
static Janet cfun_console_set_mode(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    HANDLE h = console_handle(argv[0]);
    DWORD mode = (DWORD) janet_getinteger64(argv, 1);
    return janet_wrap_boolean(h != INVALID_HANDLE_VALUE && SetConsoleMode(h, mode));
}

/* (console-code-pages) -> [input output] */
static Janet cfun_console_code_pages(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    Janet pair[2] = {janet_wrap_number(GetConsoleCP()), janet_wrap_number(GetConsoleOutputCP())};
    return janet_wrap_tuple(janet_tuple_n(pair, 2));
}

/* (console-set-code-pages input output) */
static Janet cfun_console_set_code_pages(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    int ok = SetConsoleCP((UINT) janet_getinteger(argv, 0));
    ok = SetConsoleOutputCP((UINT) janet_getinteger(argv, 1)) && ok;
    return janet_wrap_boolean(ok);
}

/* (console-size) -> [columns rows] of the screen buffer's window, or nil */
static Janet cfun_console_size(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    CONSOLE_SCREEN_BUFFER_INFO info;
    HANDLE h = console_handle(janet_ckeywordv("out"));
    if (h == INVALID_HANDLE_VALUE || !GetConsoleScreenBufferInfo(h, &info)) return janet_wrap_nil();
    Janet pair[2] = {janet_wrap_number(info.srWindow.Right - info.srWindow.Left + 1),
                     janet_wrap_number(info.srWindow.Bottom - info.srWindow.Top + 1)};
    return janet_wrap_tuple(janet_tuple_n(pair, 2));
}

/* (console-read) -> every input record waiting on CONIN$, raw: a buffer of
 * 20-byte INPUT_RECORDs, empty when none waits; nil once the console is
 * gone.  Never blocks: only as many records as are waiting are read. */
static Janet cfun_console_read(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    HANDLE h = console_handle(janet_ckeywordv("in"));
    if (h == INVALID_HANDLE_VALUE) return janet_wrap_nil();
    JanetBuffer *out = janet_buffer(0);
    for (;;) {
        DWORD waiting = 0, got = 0;
        if (!GetNumberOfConsoleInputEvents(h, &waiting)) {
            if (out->count == 0) return janet_wrap_nil();
            break;
        }
        if (waiting == 0) break;
        if (waiting > 1024) waiting = 1024;
        janet_buffer_extra(out, (int32_t)(waiting * sizeof(INPUT_RECORD)));
        if (!ReadConsoleInputW(h, (INPUT_RECORD *)(out->data + out->count), waiting, &got) || got == 0)
            break;
        out->count += (int32_t)(got * sizeof(INPUT_RECORD));
    }
    return janet_wrap_buffer(out);
}

/* (console-write bytes) -> the bytes written to CONOUT$, all of them */
static Janet cfun_console_write(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    JanetByteView b = janet_getbytes(argv, 0);
    HANDLE h = console_handle(janet_ckeywordv("out"));
    if (h == INVALID_HANDLE_VALUE) win_panic("CONOUT$");
    int32_t done = 0;
    while (done < b.len) {
        DWORD n = 0;
        if (!WriteFile(h, b.bytes + done, (DWORD)(b.len - done), &n, NULL)) win_panic("console write");
        done += (int32_t) n;
    }
    return janet_wrap_number(done);
}

/* (console-close) -> let go of CONIN$ and CONOUT$ */
static Janet cfun_console_close(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    if (console_in != INVALID_HANDLE_VALUE) CloseHandle(console_in);
    if (console_out != INVALID_HANDLE_VALUE) CloseHandle(console_out);
    console_in = console_out = INVALID_HANDLE_VALUE;
    return janet_wrap_nil();
}

/* ---- junctions: install.ps1's `current' ---- */

/* REPARSE_DATA_BUFFER's mount point form, which mingw's headers keep in
 * the driver kit. */
typedef struct {
    DWORD tag;
    WORD length;
    WORD reserved;
    WORD substitute_offset, substitute_length, print_offset, print_length;
    WCHAR path[1];
} MountPointBuffer;

typedef struct {
    DWORD tag;
    WORD length;
    WORD reserved;
    WORD substitute_offset, substitute_length, print_offset, print_length;
    ULONG flags;
    WCHAR path[1];
} SymlinkBuffer;

#ifndef IO_REPARSE_TAG_MOUNT_POINT
#define IO_REPARSE_TAG_MOUNT_POINT 0xA0000003L
#endif
#ifndef IO_REPARSE_TAG_SYMLINK
#define IO_REPARSE_TAG_SYMLINK 0xA000000CL
#endif

/* (junction-create link target): a junction at LINK, a new folder, naming
 * the folder TARGET (absolute) -- New-Item -ItemType Junction. */
static Janet cfun_junction_create(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    wchar_t *link = wide((const char *) janet_getstring(argv, 0));
    wchar_t *target = wide((const char *) janet_getstring(argv, 1));
    wchar_t full[MAX_PATH * 4];
    DWORD n = GetFullPathNameW(target, MAX_PATH * 4, full, NULL);
    janet_sfree(target);
    if (n == 0 || n >= MAX_PATH * 4) { janet_sfree(link); win_panic("junction target"); }
    while (n > 3 && (full[n - 1] == L'\\' || full[n - 1] == L'/')) full[--n] = 0;
    for (DWORD i = 0; i < n; i++) if (full[i] == L'/') full[i] = L'\\';
    /* SubstituteName \??\C:\path, then PrintName C:\path, each terminated */
    size_t sub = (4 + n) * sizeof(WCHAR), print = n * sizeof(WCHAR);
    size_t size = offsetof(MountPointBuffer, path) + sub + print + 2 * sizeof(WCHAR);
    MountPointBuffer *rb = (MountPointBuffer *) janet_smalloc(size);
    memset(rb, 0, size);
    rb->tag = IO_REPARSE_TAG_MOUNT_POINT;
    rb->length = (WORD)(size - 8);
    rb->substitute_offset = 0;
    rb->substitute_length = (WORD) sub;
    rb->print_offset = (WORD)(sub + sizeof(WCHAR));
    rb->print_length = (WORD) print;
    memcpy(rb->path, L"\\??\\", 4 * sizeof(WCHAR));
    memcpy(rb->path + 4, full, n * sizeof(WCHAR));
    memcpy((char *) rb->path + rb->print_offset, full, print);
    if (!CreateDirectoryW(link, NULL)) {
        janet_sfree(rb); janet_sfree(link);
        win_panic("junction folder");
    }
    HANDLE h = CreateFileW(link, GENERIC_WRITE, 0, NULL, OPEN_EXISTING,
                           FILE_FLAG_OPEN_REPARSE_POINT | FILE_FLAG_BACKUP_SEMANTICS, NULL);
    DWORD ret = 0;
    BOOL ok = h != INVALID_HANDLE_VALUE &&
              DeviceIoControl(h, FSCTL_SET_REPARSE_POINT, rb, (DWORD) size, NULL, 0, &ret, NULL);
    DWORD err = GetLastError();
    if (h != INVALID_HANDLE_VALUE) CloseHandle(h);
    janet_sfree(rb);
    if (!ok) {
        RemoveDirectoryW(link);
        janet_sfree(link);
        SetLastError(err);
        win_panic("junction");
    }
    janet_sfree(link);
    return janet_wrap_nil();
}

/* (link-target path) -> the folder the junction or symbolic link at PATH
 * names, or nil when PATH is neither */
static Janet cfun_link_target(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    wchar_t *path = wide((const char *) janet_getstring(argv, 0));
    HANDLE h = CreateFileW(path, 0, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL,
                           OPEN_EXISTING, FILE_FLAG_OPEN_REPARSE_POINT | FILE_FLAG_BACKUP_SEMANTICS, NULL);
    janet_sfree(path);
    if (h == INVALID_HANDLE_VALUE) return janet_wrap_nil();
    union { MountPointBuffer m; SymlinkBuffer s; char bytes[16 * 1024]; } rb;
    DWORD got = 0;
    BOOL ok = DeviceIoControl(h, FSCTL_GET_REPARSE_POINT, NULL, 0, &rb, sizeof(rb), &got, NULL);
    CloseHandle(h);
    if (!ok) return janet_wrap_nil();
    const WCHAR *base;
    WORD off, len;
    if (rb.m.tag == IO_REPARSE_TAG_MOUNT_POINT) {
        base = rb.m.path; off = rb.m.substitute_offset; len = rb.m.substitute_length;
        if (rb.m.print_length) { off = rb.m.print_offset; len = rb.m.print_length; }
    } else if (rb.s.tag == IO_REPARSE_TAG_SYMLINK) {
        base = rb.s.path; off = rb.s.substitute_offset; len = rb.s.substitute_length;
        if (rb.s.print_length) { off = rb.s.print_offset; len = rb.s.print_length; }
    } else {
        return janet_wrap_nil();
    }
    const WCHAR *w = (const WCHAR *)((const char *) base + off);
    int count = len / sizeof(WCHAR);
    if (count >= 4 && w[0] == L'\\' && w[1] == L'?' && w[2] == L'?' && w[3] == L'\\') {
        w += 4;
        count -= 4;
    }
    return narrow(w, count);
}

static Janet final_path_of(HANDLE h) {
    wchar_t name[4096];
    DWORD n = GetFinalPathNameByHandleW(h, name, 4096, 0);
    CloseHandle(h);
    if (n == 0 || n >= 4096) return janet_wrap_nil();
    if (n >= 8 && !wcsncmp(name, L"\\\\?\\UNC\\", 8)) {
        name[6] = L'\\';
        return narrow(name + 6, (int) n - 6);
    }
    if (n >= 4 && !wcsncmp(name, L"\\\\?\\", 4)) return narrow(name + 4, (int) n - 4);
    return narrow(name, (int) n);
}

static HANDLE open_for_name(const wchar_t *path) {
    return CreateFileW(path, 0, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL,
                       OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, NULL);
}

/* (self-path) -> the executable this process runs, links and junctions
 * followed: what /proc/self/exe reads on Linux */
static Janet cfun_self_path(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    wchar_t module[4096];
    DWORD n = GetModuleFileNameW(NULL, module, 4096);
    if (n == 0 || n >= 4096) return janet_wrap_nil();
    HANDLE h = open_for_name(module);
    if (h == INVALID_HANDLE_VALUE) return narrow(module, (int) n);
    return final_path_of(h);
}

/* (final-path path) -> PATH with every link and junction on the way to it
 * followed, as its own handle names it (GetFinalPathNameByHandleW, upstream's
 * real-path): a binary started through the installer's `current' junction
 * reads the release folder it lies in.  nil when nothing is there. */
static Janet cfun_final_path(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    wchar_t *path = wide((const char *) janet_getstring(argv, 0));
    HANDLE h = open_for_name(path);
    janet_sfree(path);
    if (h == INVALID_HANDLE_VALUE) return janet_wrap_nil();
    return final_path_of(h);
}

/* ---- the workspace journal: ReadDirectoryChangesW over a tree ---- */

#define JOURNAL_BUFFER 65536
#define JOURNAL_FILTER 0x5F /* FILE_NOTIFY_CHANGE_ FILE_NAME DIR_NAME ATTRIBUTES SIZE LAST_WRITE CREATION */

typedef struct {
    HANDLE dir, port;
    OVERLAPPED ov;
    DWORD process;
    int open;
    DWORD buffer[JOURNAL_BUFFER / sizeof(DWORD)];
} Journal;

static void journal_close(Journal *j) {
    if (j->open) {
        CloseHandle(j->dir);
        CloseHandle(j->port);
        j->open = 0;
    }
}

static int journal_gc(void *p, size_t len) {
    (void) len;
    journal_close((Journal *) p);
    return 0;
}

static const JanetAbstractType journal_type = {
    "ncsys/journal", journal_gc, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL
};

static int journal_arm(Journal *j) {
    memset(&j->ov, 0, sizeof(j->ov));
    return ReadDirectoryChangesW(j->dir, j->buffer, JOURNAL_BUFFER, TRUE, JOURNAL_FILTER, NULL, &j->ov, NULL) != 0;
}

/* (journal-open root) -> the change feed of the tree at ROOT, armed, or nil
 * when Windows gives none */
static Janet cfun_journal_open(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    wchar_t *root = wide((const char *) janet_getstring(argv, 0));
    size_t n = wcslen(root);
    while (n > 3 && (root[n - 1] == L'\\' || root[n - 1] == L'/')) root[--n] = 0;
    HANDLE dir = CreateFileW(root, FILE_LIST_DIRECTORY,
                             FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL, OPEN_EXISTING,
                             FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OVERLAPPED, NULL);
    janet_sfree(root);
    if (dir == INVALID_HANDLE_VALUE) return janet_wrap_nil();
    HANDLE port = CreateIoCompletionPort(dir, NULL, 1, 1);
    if (!port) {
        CloseHandle(dir);
        return janet_wrap_nil();
    }
    Journal *j = (Journal *) janet_abstract(&journal_type, sizeof(Journal));
    memset(j, 0, offsetof(Journal, buffer));
    j->dir = dir;
    j->port = port;
    j->open = 1;
    j->process = GetCurrentProcessId();
    if (!journal_arm(j)) {
        journal_close(j);
        return janet_wrap_nil();
    }
    return janet_wrap_abstract(j);
}

/* (journal-harvest journal) -> what the feed's completed reads say, without
 * waiting: an array with, per read, the tuple of the relative paths it named
 * (a backslash between folders), or :unknown for a read that failed or
 * overflowed, and a last :unknown when 64 reads did not drain it; nil once
 * the journal cannot be re-armed, or belongs to another process. */
static Janet cfun_journal_harvest(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    Journal *j = (Journal *) janet_getabstract(argv, 0, &journal_type);
    if (!j->open || j->process != GetCurrentProcessId()) return janet_wrap_nil();
    JanetArray *out = janet_array(0);
    for (int round = 0;; round++) {
        if (round == 64) {
            janet_array_push(out, janet_ckeywordv("unknown"));
            break;
        }
        DWORD bytes = 0;
        ULONG_PTR key = 0;
        LPOVERLAPPED done = NULL;
        BOOL ok = GetQueuedCompletionStatus(j->port, &bytes, &key, &done, 0);
        if (!ok && !done) break; /* nothing completed */
        if (!ok || bytes == 0) {
            janet_array_push(out, janet_ckeywordv("unknown"));
        } else {
            JanetArray *names = janet_array(0);
            const char *base = (const char *) j->buffer;
            DWORD at = 0;
            for (;;) {
                const FILE_NOTIFY_INFORMATION *fni = (const FILE_NOTIFY_INFORMATION *)(base + at);
                DWORD len = fni->FileNameLength;
                if (at + 12 + len > bytes) len = bytes > at + 12 ? bytes - at - 12 : 0;
                janet_array_push(names, narrow(fni->FileName, (int)(len / sizeof(WCHAR))));
                if (fni->NextEntryOffset == 0 || at + fni->NextEntryOffset >= bytes) break;
                at += fni->NextEntryOffset;
            }
            janet_array_push(out, janet_wrap_tuple(janet_tuple_n(names->data, names->count)));
        }
        if (!journal_arm(j)) return janet_wrap_nil();
    }
    return janet_wrap_array(out);
}

/* (journal-close journal) */
static Janet cfun_journal_close(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    journal_close((Journal *) janet_getabstract(argv, 0, &journal_type));
    return janet_wrap_nil();
}

/* ---- processes ---- */

/* ARGV quoted the way the C runtime unquotes it (CommandLineToArgvW):
 * an argument that is empty or holds a space, a tab or a quote is quoted,
 * and the backslashes before a quote doubled. */
static wchar_t *command_line(JanetView args) {
    JanetBuffer *b = janet_buffer(64);
    for (int32_t i = 0; i < args.len; i++) {
        const uint8_t *a = janet_to_string(args.items[i]);
        int32_t n = janet_string_length(a);
        if (i) janet_buffer_push_u8(b, ' ');
        int quote = n == 0;
        for (int32_t k = 0; k < n; k++)
            if (a[k] == ' ' || a[k] == '\t' || a[k] == '"' || a[k] == '\n' || a[k] == '\v') quote = 1;
        if (!quote) {
            janet_buffer_push_bytes(b, a, n);
            continue;
        }
        janet_buffer_push_u8(b, '"');
        for (int32_t k = 0; k < n; k++) {
            int32_t slashes = 0;
            while (k < n && a[k] == '\\') { slashes++; k++; }
            if (k == n) {
                for (int32_t s = 0; s < 2 * slashes; s++) janet_buffer_push_u8(b, '\\');
                break;
            }
            if (a[k] == '"') {
                for (int32_t s = 0; s < 2 * slashes + 1; s++) janet_buffer_push_u8(b, '\\');
            } else {
                for (int32_t s = 0; s < slashes; s++) janet_buffer_push_u8(b, '\\');
            }
            janet_buffer_push_u8(b, a[k]);
        }
        janet_buffer_push_u8(b, '"');
    }
    janet_buffer_push_u8(b, 0);
    return wide((const char *) b->data);
}

/* Start ARGV under FLAGS with the three inheritable HANDLES as its standard
 * input, output and error, and no other handle of this process.  => pid */
static DWORD start_process(JanetView args, HANDLE std[3], DWORD flags) {
    if (args.len < 1) janet_panic("empty command");
    wchar_t *line = command_line(args);
    SIZE_T size = 0;
    InitializeProcThreadAttributeList(NULL, 1, 0, &size);
    LPPROC_THREAD_ATTRIBUTE_LIST attrs = (LPPROC_THREAD_ATTRIBUTE_LIST) janet_smalloc(size);
    HANDLE inherit[3];
    int count = 0;
    for (int i = 0; i < 3; i++) {
        int seen = 0;
        for (int k = 0; k < count; k++) if (inherit[k] == std[i]) seen = 1;
        if (!seen) inherit[count++] = std[i];
    }
    InitializeProcThreadAttributeList(attrs, 1, 0, &size);
    UpdateProcThreadAttribute(attrs, 0, PROC_THREAD_ATTRIBUTE_HANDLE_LIST, inherit,
                              (SIZE_T) count * sizeof(HANDLE), NULL, NULL);
    STARTUPINFOEXW si;
    PROCESS_INFORMATION pi;
    memset(&si, 0, sizeof(si));
    memset(&pi, 0, sizeof(pi));
    si.StartupInfo.cb = sizeof(si);
    si.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
    si.StartupInfo.hStdInput = std[0];
    si.StartupInfo.hStdOutput = std[1];
    si.StartupInfo.hStdError = std[2];
    si.lpAttributeList = attrs;
    BOOL ok = CreateProcessW(NULL, line, NULL, NULL, TRUE,
                             flags | EXTENDED_STARTUPINFO_PRESENT | CREATE_UNICODE_ENVIRONMENT,
                             NULL, NULL, &si.StartupInfo, &pi);
    DWORD err = GetLastError();
    DeleteProcThreadAttributeList(attrs);
    janet_sfree(attrs);
    janet_sfree(line);
    if (!ok) {
        SetLastError(err);
        win_panic("CreateProcess");
    }
    CloseHandle(pi.hThread);
    CloseHandle(pi.hProcess);
    return pi.dwProcessId;
}

static HANDLE inheritable(HANDLE h) {
    HANDLE copy = INVALID_HANDLE_VALUE;
    if (h == NULL || h == INVALID_HANDLE_VALUE ||
        !DuplicateHandle(GetCurrentProcess(), h, GetCurrentProcess(), &copy, 0, TRUE, DUPLICATE_SAME_ACCESS))
        return INVALID_HANDLE_VALUE;
    return copy;
}

static HANDLE open_null(int write) {
    SECURITY_ATTRIBUTES sa = {sizeof(sa), NULL, TRUE};
    return CreateFileW(L"NUL", write ? GENERIC_WRITE : GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE,
                       &sa, OPEN_EXISTING, 0, NULL);
}

/* (spawn-detached argv log) -> pid: ARGV started with DETACHED_PROCESS --
 * no console, so the console that closes over this process takes nothing
 * with it -- stdin NUL, stdout and stderr appended to LOG. */
static Janet cfun_spawn_detached(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    JanetView args = janet_getindexed(argv, 0);
    wchar_t *log = wide((const char *) janet_getstring(argv, 1));
    SECURITY_ATTRIBUTES sa = {sizeof(sa), NULL, TRUE};
    HANDLE out = CreateFileW(log, FILE_APPEND_DATA, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                             &sa, OPEN_ALWAYS, FILE_ATTRIBUTE_NORMAL, NULL);
    janet_sfree(log);
    if (out == INVALID_HANDLE_VALUE) win_panic("log");
    HANDLE in = open_null(0);
    HANDLE std[3] = {in, out, out};
    DWORD pid = 0;
    JanetTryState t;
    janet_try_init(&t);
    if (!setjmp(t.buf)) {
        pid = start_process(args, std, DETACHED_PROCESS | CREATE_NEW_PROCESS_GROUP);
        janet_restore(&t);
    } else {
        janet_restore(&t);
        CloseHandle(in);
        CloseHandle(out);
        janet_panicv(t.payload);
    }
    CloseHandle(in);
    CloseHandle(out);
    return janet_wrap_number(pid);
}

/* (start-successor argv) -> pid: ARGV started as an exec would run it in
 * this process's place: this process's standard handles (NUL for one it
 * lacks), on its console when it has one, detached when it has none (else
 * Windows would hand it a console window of its own). */
static Janet cfun_start_successor(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    JanetView args = janet_getindexed(argv, 0);
    DWORD ids[1];
    DWORD flags = GetConsoleProcessList(ids, 1) == 0 ? DETACHED_PROCESS : 0;
    HANDLE std[3];
    DWORD which[3] = {STD_INPUT_HANDLE, STD_OUTPUT_HANDLE, STD_ERROR_HANDLE};
    for (int i = 0; i < 3; i++) {
        std[i] = inheritable(GetStdHandle(which[i]));
        if (std[i] == INVALID_HANDLE_VALUE) std[i] = open_null(i != 0);
    }
    DWORD pid = 0;
    JanetTryState t;
    janet_try_init(&t);
    if (!setjmp(t.buf)) {
        pid = start_process(args, std, flags);
        janet_restore(&t);
    } else {
        janet_restore(&t);
        for (int i = 0; i < 3; i++) CloseHandle(std[i]);
        janet_panicv(t.payload);
    }
    for (int i = 0; i < 3; i++) CloseHandle(std[i]);
    return janet_wrap_number(pid);
}

/* (pid-live? pid) -> whether process PID exists: a query handle reporting
 * STILL_ACTIVE, or an access refusal, which names a process that is there */
static Janet cfun_pid_live(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    DWORD pid = (DWORD) janet_getinteger64(argv, 0);
    HANDLE p = OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, pid);
    if (!p) return janet_wrap_boolean(GetLastError() == ERROR_ACCESS_DENIED);
    DWORD code = 0;
    BOOL ok = GetExitCodeProcess(p, &code);
    CloseHandle(p);
    return janet_wrap_boolean(ok && code == STILL_ACTIVE);
}

/* (stdin-kind) -> :pipe, :file or nil: what stdin's handle is as a launch
 * reads it (upstream's stdin-kind, GetFileType): a console is neither */
static Janet cfun_stdin_kind(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    HANDLE h = GetStdHandle(STD_INPUT_HANDLE);
    if (h == NULL || h == INVALID_HANDLE_VALUE) return janet_wrap_nil();
    switch (GetFileType(h)) {
        case FILE_TYPE_PIPE: return janet_ckeywordv("pipe");
        case FILE_TYPE_DISK: return janet_ckeywordv("file");
        default: return janet_wrap_nil();
    }
}

/* Job objects: PID -> the job holding that child's tree (os.lisp's
 * *child-jobs*).  Windows keeps no process group, and a shell's grandchild
 * names a parent that has exited: a job holds every process started inside
 * it, whatever became of its parent. */
typedef struct JobEntry { DWORD pid; HANDLE job; struct JobEntry *next; } JobEntry;
static JobEntry *jobs = NULL;

static JobEntry **job_find(DWORD pid) {
    JobEntry **e = &jobs;
    while (*e && (*e)->pid != pid) e = &(*e)->next;
    return e;
}

/* (job-enroll pid) -> whether the child PID now runs in a job of its own */
static Janet cfun_job_enroll(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    DWORD pid = (DWORD) janet_getinteger64(argv, 0);
    if (*job_find(pid)) return janet_wrap_true();
    HANDLE job = CreateJobObjectW(NULL, NULL);
    if (!job) return janet_wrap_false();
    HANDLE p = OpenProcess(PROCESS_SET_QUOTA | PROCESS_TERMINATE, FALSE, pid);
    if (!p || !AssignProcessToJobObject(job, p)) {
        if (p) CloseHandle(p);
        CloseHandle(job);
        return janet_wrap_false();
    }
    CloseHandle(p);
    JobEntry *e = (JobEntry *) janet_malloc(sizeof(JobEntry));
    e->pid = pid;
    e->job = job;
    e->next = jobs;
    jobs = e;
    return janet_wrap_true();
}

/* (job-kill pid) -> whether the job holding PID's tree was ended */
static Janet cfun_job_kill(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    JobEntry *e = *job_find((DWORD) janet_getinteger64(argv, 0));
    return janet_wrap_boolean(e && TerminateJobObject(e->job, 1));
}

/* (job-release pid) -> let go of the reaped child PID's job, leaving what
 * still runs in it running */
static Janet cfun_job_release(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    JobEntry **at = job_find((DWORD) janet_getinteger64(argv, 0));
    if (*at) {
        JobEntry *e = *at;
        *at = e->next;
        CloseHandle(e->job);
        janet_free(e);
    }
    return janet_wrap_nil();
}

/* (replace-file from to) -> FROM renamed over TO in one step
 * (MoveFileExW, REPLACE_EXISTING): nil, or the Windows error number when
 * refused, for the caller's retry of a file another process holds */
static Janet cfun_replace_file(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    wchar_t *from = wide((const char *) janet_getstring(argv, 0));
    wchar_t *to = wide((const char *) janet_getstring(argv, 1));
    BOOL ok = MoveFileExW(from, to, MOVEFILE_REPLACE_EXISTING | MOVEFILE_WRITE_THROUGH);
    DWORD err = GetLastError();
    janet_sfree(from);
    janet_sfree(to);
    return ok ? janet_wrap_nil() : janet_wrap_number(err);
}

#else /* not Windows */

#define WINDOWS_ONLY(name) \
    static Janet name(int32_t argc, Janet *argv) { \
        (void) argc; (void) argv; \
        janet_panic("ncsys: a Windows call, and this is not Windows"); \
    }
WINDOWS_ONLY(cfun_console_mode)
WINDOWS_ONLY(cfun_console_set_mode)
WINDOWS_ONLY(cfun_console_code_pages)
WINDOWS_ONLY(cfun_console_set_code_pages)
WINDOWS_ONLY(cfun_console_size)
WINDOWS_ONLY(cfun_console_read)
WINDOWS_ONLY(cfun_console_write)
WINDOWS_ONLY(cfun_console_close)
WINDOWS_ONLY(cfun_junction_create)
WINDOWS_ONLY(cfun_link_target)
WINDOWS_ONLY(cfun_final_path)
WINDOWS_ONLY(cfun_self_path)
WINDOWS_ONLY(cfun_journal_open)
WINDOWS_ONLY(cfun_journal_harvest)
WINDOWS_ONLY(cfun_journal_close)
WINDOWS_ONLY(cfun_spawn_detached)
WINDOWS_ONLY(cfun_start_successor)
WINDOWS_ONLY(cfun_stdin_kind)
WINDOWS_ONLY(cfun_job_enroll)
WINDOWS_ONLY(cfun_job_kill)
WINDOWS_ONLY(cfun_job_release)
WINDOWS_ONLY(cfun_replace_file)

#endif

/* ---- win-native-proc ---- */
/*
 * The platform layer under the calls that once went through a program:
 * opening a URL or file with the desktop's handler, asking whether a
 * process lives, ending a process tree, a file's modification time to the
 * nanosecond, and the clipboard's picture.  On Windows each is the Win32
 * call itself (ShellExecuteExW, OpenProcess/GetExitCodeProcess, a
 * CreateToolhelp32Snapshot walk with TerminateProcess, the clipboard with
 * WIC for its bitmap); on POSIX the POSIX call (kill(2), stat(2)'s
 * st_mtim).  What a platform has no call for refuses there.
 */

/* (modified path) -> PATH's modification time in seconds since the epoch,
 * its fraction kept (stat(2)'s st_mtim; on Windows the last write time
 * GetFileAttributesExW reads), links followed; nil when nothing is there.
 * Janet's os/stat answers whole seconds, too coarse for "written since". */
static Janet cfun_modified(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
#ifdef _WIN32
    wchar_t *path = wide((const char *) janet_getstring(argv, 0));
    WIN32_FILE_ATTRIBUTE_DATA d;
    BOOL ok = GetFileAttributesExW(path, GetFileExInfoStandard, &d);
    janet_sfree(path);
    if (!ok) return janet_wrap_nil();
    ULARGE_INTEGER t;
    t.LowPart = d.ftLastWriteTime.dwLowDateTime;
    t.HighPart = d.ftLastWriteTime.dwHighDateTime;
    /* 100 ns units since 1601-01-01 */
    long long since_epoch = (long long) t.QuadPart - 116444736000000000LL;
    return janet_wrap_number((double) (since_epoch / 10000000LL) + (double) (since_epoch % 10000000LL) / 1e7);
#else
    struct stat st;
    if (stat((const char *) janet_getstring(argv, 0), &st) != 0) return janet_wrap_nil();
#ifdef __APPLE__
    return janet_wrap_number((double) st.st_mtimespec.tv_sec + (double) st.st_mtimespec.tv_nsec / 1e9);
#else
    return janet_wrap_number((double) st.st_mtim.tv_sec + (double) st.st_mtim.tv_nsec / 1e9);
#endif
#endif
}

#ifdef _WIN32

/* (shell-open target) -> whether the shell's open verb took TARGET -- a web
 * URL, a file URI or a path -- and handed it to the handler the desktop
 * associates with it (ShellExecuteExW; what `start' and url.dll call).
 * Waits only for the hand-over, never for the handler. */
static Janet cfun_shell_open(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    wchar_t *target = wide((const char *) janet_getstring(argv, 0));
    /* The shell's handlers may be COM objects: an apartment, as the
     * documentation asks, unless this thread already has one. */
    HRESULT co = CoInitializeEx(NULL, COINIT_APARTMENTTHREADED | COINIT_DISABLE_OLE1DDE);
    SHELLEXECUTEINFOW info;
    memset(&info, 0, sizeof(info));
    info.cbSize = sizeof(info);
    info.fMask = SEE_MASK_NOASYNC | SEE_MASK_FLAG_NO_UI;
    info.lpVerb = L"open";
    info.lpFile = target;
    info.nShow = SW_SHOWNORMAL;
    BOOL ok = ShellExecuteExW(&info);
    if (SUCCEEDED(co)) CoUninitialize();
    janet_sfree(target);
    return janet_wrap_boolean(ok);
}

static int creation_time(DWORD pid, ULONGLONG *out) {
    HANDLE p = OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, pid);
    if (!p) return 0;
    FILETIME created, exited, kernel, user;
    BOOL ok = GetProcessTimes(p, &created, &exited, &kernel, &user);
    CloseHandle(p);
    if (!ok) return 0;
    *out = ((ULONGLONG) created.dwHighDateTime << 32) | created.dwLowDateTime;
    return 1;
}

/* (pid-kill-tree pid) -> how many processes of PID's tree were ended: PID
 * and every process descended from it, as one CreateToolhelp32Snapshot
 * finds them, the deepest first, each by TerminateProcess -- what
 * `taskkill /T /F' does, for a child no job object holds.  A process whose
 * parent's pid was reused is no descendant: a child is counted only when it
 * started after the parent it names. */
static Janet cfun_pid_kill_tree(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    DWORD root = (DWORD) janet_getinteger64(argv, 0);
    DWORD self = GetCurrentProcessId();
    if (root == 0 || root == self) return janet_wrap_number(0);
    HANDLE snap = CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
    if (snap == INVALID_HANDLE_VALUE) win_panic("CreateToolhelp32Snapshot");
    int32_t cap = 256, n = 0;
    DWORD *pids = (DWORD *) janet_malloc(sizeof(DWORD) * 2 * (size_t) cap);
    PROCESSENTRY32W pe;
    pe.dwSize = sizeof(pe);
    for (BOOL more = Process32FirstW(snap, &pe); more; more = Process32NextW(snap, &pe)) {
        if (n == cap) {
            cap *= 2;
            pids = (DWORD *) janet_realloc(pids, sizeof(DWORD) * 2 * (size_t) cap);
        }
        pids[2 * n] = pe.th32ProcessID;
        pids[2 * n + 1] = pe.th32ParentProcessID;
        n++;
    }
    CloseHandle(snap);
    /* The tree, breadth first: tree[0] is the root. */
    DWORD *tree = (DWORD *) janet_malloc(sizeof(DWORD) * ((size_t) n + 1));
    int32_t count = 0;
    tree[count++] = root;
    for (int32_t at = 0; at < count; at++) {
        ULONGLONG parent_born = 0;
        int known = creation_time(tree[at], &parent_born);
        for (int32_t i = 0; i < n; i++) {
            DWORD pid = pids[2 * i];
            if (pids[2 * i + 1] != tree[at] || pid == self || pid == 0 || pid == tree[at]) continue;
            int seen = 0;
            for (int32_t k = 0; k < count && !seen; k++) seen = tree[k] == pid;
            if (seen || count > n) continue;
            ULONGLONG born = 0;
            if (known && creation_time(pid, &born) && born < parent_born) continue;
            tree[count++] = pid;
        }
    }
    janet_free(pids);
    int32_t ended = 0;
    for (int32_t k = count - 1; k >= 0; k--) {
        HANDLE p = OpenProcess(PROCESS_TERMINATE, FALSE, tree[k]);
        if (!p) continue;
        if (TerminateProcess(p, 1)) ended++;
        CloseHandle(p);
    }
    janet_free(tree);
    return janet_wrap_number(ended);
}

/* The clipboard's bitmap (CF_BITMAP, which Windows makes from any DIB put
 * there) as the bytes of a PNG, by the Windows Imaging Component; nil when
 * a step fails. */
static Janet bitmap_png(HBITMAP bitmap) {
    Janet result = janet_wrap_nil();
    IWICImagingFactory *factory = NULL;
    IWICBitmap *source = NULL;
    IStream *stream = NULL;
    IWICBitmapEncoder *encoder = NULL;
    IWICBitmapFrameEncode *frame = NULL;
    IPropertyBag2 *props = NULL;
    if (FAILED(CoCreateInstance(&CLSID_WICImagingFactory, NULL, CLSCTX_INPROC_SERVER,
                                &IID_IWICImagingFactory, (void **) &factory))) goto done;
    if (FAILED(IWICImagingFactory_CreateBitmapFromHBITMAP(factory, bitmap, NULL, WICBitmapIgnoreAlpha, &source))) goto done;
    if (FAILED(CreateStreamOnHGlobal(NULL, TRUE, &stream))) goto done;
    if (FAILED(IWICImagingFactory_CreateEncoder(factory, &GUID_ContainerFormatPng, NULL, &encoder))) goto done;
    if (FAILED(IWICBitmapEncoder_Initialize(encoder, stream, WICBitmapEncoderNoCache))) goto done;
    if (FAILED(IWICBitmapEncoder_CreateNewFrame(encoder, &frame, &props))) goto done;
    if (FAILED(IWICBitmapFrameEncode_Initialize(frame, props))) goto done;
    if (FAILED(IWICBitmapFrameEncode_WriteSource(frame, (IWICBitmapSource *) source, NULL))) goto done;
    if (FAILED(IWICBitmapFrameEncode_Commit(frame))) goto done;
    if (FAILED(IWICBitmapEncoder_Commit(encoder))) goto done;
    {
        LARGE_INTEGER zero;
        ULARGE_INTEGER end;
        zero.QuadPart = 0;
        if (FAILED(IStream_Seek(stream, zero, STREAM_SEEK_CUR, &end))) goto done;
        HGLOBAL g = NULL;
        if (FAILED(GetHGlobalFromStream(stream, &g))) goto done;
        void *bytes = GlobalLock(g);
        if (bytes && end.QuadPart <= (ULONGLONG) GlobalSize(g) && end.QuadPart < 0x7fffffff) {
            result = janet_stringv((const uint8_t *) bytes, (int32_t) end.QuadPart);
        }
        if (bytes) GlobalUnlock(g);
    }
done:
    if (props) IPropertyBag2_Release(props);
    if (frame) IWICBitmapFrameEncode_Release(frame);
    if (encoder) IWICBitmapEncoder_Release(encoder);
    if (stream) IStream_Release(stream);
    if (source) IWICBitmap_Release(source);
    if (factory) IWICImagingFactory_Release(factory);
    return result;
}

/* (clipboard-image) -> what the clipboard holds as a picture: [:png BYTES]
 * for the PNG a browser or the snipping tool registers, else [:files PATHS]
 * for files copied in Explorer (CF_HDROP; the caller picks the image), else
 * [:png BYTES] for the bitmap a screenshot key leaves, encoded by WIC; nil
 * when it holds none of them, or another program holds it open. */
static Janet cfun_clipboard_image(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    int open = 0;
    for (int tries = 0; tries < 10 && !(open = OpenClipboard(NULL)); tries++) Sleep(10);
    if (!open) return janet_wrap_nil();
    Janet result = janet_wrap_nil();
    UINT png = RegisterClipboardFormatW(L"PNG");
    if (png && IsClipboardFormatAvailable(png)) {
        HANDLE h = GetClipboardData(png);
        void *bytes = h ? GlobalLock(h) : NULL;
        if (bytes) {
            SIZE_T size = GlobalSize(h);
            if (size > 0 && size < 0x7fffffff) {
                Janet pair[2] = {janet_ckeywordv("png"), janet_stringv((const uint8_t *) bytes, (int32_t) size)};
                result = janet_wrap_tuple(janet_tuple_n(pair, 2));
            }
            GlobalUnlock(h);
        }
    }
    if (janet_checktype(result, JANET_NIL) && IsClipboardFormatAvailable(CF_HDROP)) {
        HDROP drop = (HDROP) GetClipboardData(CF_HDROP);
        UINT files = drop ? DragQueryFileW(drop, 0xFFFFFFFF, NULL, 0) : 0;
        if (files > 0) {
            JanetArray *paths = janet_array((int32_t) files);
            for (UINT i = 0; i < files; i++) {
                UINT len = DragQueryFileW(drop, i, NULL, 0);
                wchar_t *name = (wchar_t *) janet_smalloc(sizeof(wchar_t) * (len + 1));
                if (DragQueryFileW(drop, i, name, len + 1) == len) janet_array_push(paths, narrow(name, (int) len));
                janet_sfree(name);
            }
            Janet pair[2] = {janet_ckeywordv("files"), janet_wrap_tuple(janet_tuple_n(paths->data, paths->count))};
            result = janet_wrap_tuple(janet_tuple_n(pair, 2));
        }
    }
    if (janet_checktype(result, JANET_NIL) && IsClipboardFormatAvailable(CF_BITMAP)) {
        HBITMAP bitmap = (HBITMAP) GetClipboardData(CF_BITMAP);
        if (bitmap) {
            HRESULT co = CoInitializeEx(NULL, COINIT_APARTMENTTHREADED | COINIT_DISABLE_OLE1DDE);
            Janet bytes = bitmap_png(bitmap);
            if (SUCCEEDED(co)) CoUninitialize();
            if (!janet_checktype(bytes, JANET_NIL)) {
                Janet pair[2] = {janet_ckeywordv("png"), bytes};
                result = janet_wrap_tuple(janet_tuple_n(pair, 2));
            }
        }
    }
    CloseClipboard();
    return result;
}

#define POSIX_ONLY(name) \
    static Janet name(int32_t argc, Janet *argv) { \
        (void) argc; (void) argv; \
        janet_panic("ncsys: a POSIX call, and this is Windows"); \
    }
POSIX_ONLY(cfun_pid_signal)

#else /* POSIX */

/* (pid-live? pid) -> whether process PID exists: kill(PID, 0), which an
 * EPERM answers for a process that is there but not this user's */
static Janet cfun_pid_live(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    int64_t pid = janet_getinteger64(argv, 0);
    if (pid <= 0) return janet_wrap_false();
    if (kill((pid_t) pid, 0) == 0) return janet_wrap_true();
    return janet_wrap_boolean(errno == EPERM);
}

/* (pid-signal pid signal) -> whether kill(2) delivered SIGNAL (a number) to
 * process PID */
static Janet cfun_pid_signal(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    int64_t pid = janet_getinteger64(argv, 0);
    int sig = janet_getinteger(argv, 1);
    if (pid <= 0) return janet_wrap_false();
    return janet_wrap_boolean(kill((pid_t) pid, sig) == 0);
}

WINDOWS_ONLY(cfun_shell_open)
WINDOWS_ONLY(cfun_pid_kill_tree)
WINDOWS_ONLY(cfun_clipboard_image)

#endif
/* ---- end win-native-proc ---- */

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
    {"console-mode", cfun_console_mode, "(console-mode which)\n\nWindows: the mode word of CONIN$ (:in) or CONOUT$ (:out), nil without a console."},
    {"console-set-mode", cfun_console_set_mode, "(console-set-mode which mode)\n\nWindows: set the console mode of :in or :out; whether it took."},
    {"console-code-pages", cfun_console_code_pages, "(console-code-pages)\n\nWindows: [input output] code pages."},
    {"console-set-code-pages", cfun_console_set_code_pages, "(console-set-code-pages input output)\n\nWindows: set both code pages."},
    {"console-size", cfun_console_size, "(console-size)\n\nWindows: [columns rows] of the console window, or nil."},
    {"console-read", cfun_console_read, "(console-read)\n\nWindows: every input record waiting on CONIN$ as raw 20-byte INPUT_RECORDs, without waiting; nil once the console is gone."},
    {"console-write", cfun_console_write, "(console-write bytes)\n\nWindows: write BYTES whole to CONOUT$."},
    {"console-close", cfun_console_close, "(console-close)\n\nWindows: close CONIN$ and CONOUT$."},
    {"junction-create", cfun_junction_create, "(junction-create link target)\n\nWindows: a junction at LINK naming the folder TARGET."},
    {"link-target", cfun_link_target, "(link-target path)\n\nWindows: the folder the junction or symbolic link at PATH names, or nil."},
    {"self-path", cfun_self_path, "(self-path)\n\nWindows: the executable this process runs, links and junctions followed."},
    {"final-path", cfun_final_path, "(final-path path)\n\nWindows: PATH with every link and junction followed (GetFinalPathNameByHandleW), or nil."},
    {"journal-open", cfun_journal_open, "(journal-open root)\n\nWindows: an armed ReadDirectoryChangesW feed over the tree at ROOT, or nil."},
    {"journal-harvest", cfun_journal_harvest, "(journal-harvest journal)\n\nWindows: per completed read, the tuple of relative paths it named or :unknown; nil once the feed failed."},
    {"journal-close", cfun_journal_close, "(journal-close journal)"},
    {"spawn-detached", cfun_spawn_detached, "(spawn-detached argv log)\n\nWindows: start ARGV with no console, stdin NUL, output appended to LOG; its pid."},
    {"start-successor", cfun_start_successor, "(start-successor argv)\n\nWindows: start ARGV in this process's place, on its standard handles and console; its pid."},
    {"stdin-kind", cfun_stdin_kind, "(stdin-kind)\n\nWindows: :pipe or :file for what stdin's handle is (GetFileType), nil for a console or nothing."},
    {"job-enroll", cfun_job_enroll, "(job-enroll pid)\n\nWindows: put the child PID in a job object of its own."},
    {"job-kill", cfun_job_kill, "(job-kill pid)\n\nWindows: end the job holding PID's tree; whether there was one."},
    {"job-release", cfun_job_release, "(job-release pid)\n\nWindows: let go of PID's job."},
    {"replace-file", cfun_replace_file, "(replace-file from to)\n\nWindows: rename FROM over TO; nil, or the Windows error number."},
    /* ---- win-native-proc ---- */
    {"modified", cfun_modified, "(modified path)\n\nPATH's modification time in seconds since the epoch, its fraction kept; nil when nothing is there."},
    {"pid-live?", cfun_pid_live, "(pid-live? pid)\n\nWhether process PID exists: OpenProcess and GetExitCodeProcess on Windows, kill(PID, 0) on POSIX."},
    {"pid-signal", cfun_pid_signal, "(pid-signal pid signal)\n\nPOSIX: kill(2) SIGNAL, a number, to PID; whether it was delivered."},
    {"pid-kill-tree", cfun_pid_kill_tree, "(pid-kill-tree pid)\n\nWindows: end PID and every process descended from it (a Toolhelp snapshot, TerminateProcess); how many ended."},
    {"shell-open", cfun_shell_open, "(shell-open target)\n\nWindows: hand TARGET, a URL or path, to the shell's open verb (ShellExecuteExW); whether it took it."},
    {"clipboard-image", cfun_clipboard_image, "(clipboard-image)\n\nWindows: [:png BYTES] or [:files PATHS] for the clipboard's picture, or nil."},
    {NULL, NULL, NULL}
};

JANET_MODULE_ENTRY(JanetTable *env) {
#ifdef _WIN32
    /* The standard streams carry bytes, as upstream's do: the C runtime's
     * text mode would write every "\n" as "\r\n" (a JSON-RPC line on ACP's
     * or MCP's stdio, a piped answer) and drop a lone "\x1a" on input. */
    _setmode(_fileno(stdin), _O_BINARY);
    _setmode(_fileno(stdout), _O_BINARY);
    _setmode(_fileno(stderr), _O_BINARY);
#endif
    janet_cfuns(env, "ncsys", cfuns);
}
