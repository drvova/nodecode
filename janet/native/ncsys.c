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
/* Windows 10's API, whatever the headers default to: an older mingw-w64
 * (Ubuntu 22.04's, which the release builds with) hides STARTUPINFOEXW,
 * CreateSymbolicLinkW, SHGetKnownFolderPath and NOTIFYICON_VERSION_4
 * behind these. */
#ifdef _WIN32
#undef _WIN32_WINNT
#undef WINVER
#undef _WIN32_IE
#undef NTDDI_VERSION
#define _WIN32_WINNT 0x0A00
#define WINVER 0x0A00
#define _WIN32_IE 0x0A00
#define NTDDI_VERSION 0x0A000000
#endif
#include <janet.h>
#include <string.h>
#include <stdlib.h>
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
#include <oleauto.h>
#include <taskschd.h>
#include <shellapi.h>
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

/* ------------------------------------------------------------- the log */

/* (write-at path offset bytes) -> nil: PATH becomes its first OFFSET bytes
 * followed by BYTES, or stays those OFFSET bytes and the system's reason is
 * raised.  The store's way back from a write that failed part way: Janet's
 * files can neither be cut nor say why a flush failed. */
#ifndef _WIN32
static Janet cfun_write_at(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 3);
    const char *path = janet_getcstring(argv, 0);
    off_t offset = (off_t) janet_getnumber(argv, 1);
    JanetByteView b = janet_getbytes(argv, 2);
    struct stat st;
    int why = 0;
    int fd = open(path, O_WRONLY | O_CLOEXEC);
    if (fd < 0) janet_panic(strerror(errno));
    int plain = fstat(fd, &st) == 0 && S_ISREG(st.st_mode);
    if (plain && st.st_size < offset) {
        close(fd);
        janet_panic("the file is shorter than it was");
    }
    if (plain && st.st_size > offset && ftruncate(fd, offset) != 0) why = errno;
    for (int32_t done = 0; !why && done < b.len;) {
        ssize_t n = pwrite(fd, b.bytes + done, (size_t) (b.len - done), offset + done);
        if (n >= 0) done += (int32_t) n;
        else if (errno != EINTR) why = errno;
    }
    if (why && plain && ftruncate(fd, offset) != 0) { /* the next call cuts it */ }
    close(fd);
    if (why) janet_panic(strerror(why));
    return janet_wrap_nil();
}
#endif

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

/* ---- win-native-archive ---- */

/* (touch-folder path): PATH's last-write time made now.  The C runtime's
 * _utime, which Janet's os/touch calls, opens its path without
 * FILE_FLAG_BACKUP_SEMANTICS and so refuses a folder: a staged release's
 * folder is touched here instead. */
static Janet cfun_touch_folder(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    wchar_t *path = wide((const char *) janet_getstring(argv, 0));
    HANDLE h = CreateFileW(path, FILE_WRITE_ATTRIBUTES, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                           NULL, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, NULL);
    janet_sfree(path);
    if (h == INVALID_HANDLE_VALUE) win_panic("touch-folder");
    FILETIME now;
    GetSystemTimeAsFileTime(&now);
    BOOL ok = SetFileTime(h, NULL, &now, &now);
    DWORD err = GetLastError();
    CloseHandle(h);
    if (!ok) {
        SetLastError(err);
        win_panic("touch-folder");
    }
    return janet_wrap_nil();
}

/* ---- win-watchdog ---- */

/* (console-wait ms) -> :ready once an input record waits on CONIN$,
 * :timeout after MS milliseconds without one, nil without a console.  The
 * force-quit watchdog's thread blocks here, a short while at a time, so
 * its own fibers (the deadline, a pause) still run between waits. */
static Janet cfun_console_wait(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    int32_t ms = janet_getinteger(argv, 0);
    HANDLE h = console_handle(janet_ckeywordv("in"));
    if (h == INVALID_HANDLE_VALUE) return janet_wrap_nil();
    switch (WaitForSingleObject(h, ms < 0 ? 0 : (DWORD) ms)) {
        case WAIT_OBJECT_0: return janet_ckeywordv("ready");
        case WAIT_TIMEOUT: return janet_ckeywordv("timeout");
        default: return janet_wrap_nil();
    }
}

/* (console-inject records) -> how many of RECORDS, raw 20-byte
 * INPUT_RECORDs, were put on CONIN$ as if typed (WriteConsoleInputW): a
 * test's keys; nil without a console */
static Janet cfun_console_inject(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    JanetByteView b = janet_getbytes(argv, 0);
    if (b.len % (int32_t) sizeof(INPUT_RECORD)) janet_panicf("not whole input records: %d bytes", b.len);
    HANDLE h = console_handle(janet_ckeywordv("in"));
    DWORD n = 0;
    if (h == INVALID_HANDLE_VALUE ||
        !WriteConsoleInputW(h, (const INPUT_RECORD *) b.bytes, (DWORD)(b.len / (int32_t) sizeof(INPUT_RECORD)), &n))
        return janet_wrap_nil();
    return janet_wrap_number((double) n);
}

/* (exit-process code): end the process now with CODE (ExitProcess), its
 * other threads with it however wedged; no Janet or C runtime teardown
 * runs, so nothing waits on them.  The force-quit watchdog's last step. */
static Janet cfun_exit_process(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    UINT code = (UINT) janet_getinteger(argv, 0);
    fflush(stdout);
    fflush(stderr);
    ExitProcess(code);
    return janet_wrap_nil();
}

/* ---- end win-watchdog ---- */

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
/* ---- win-native-archive ---- */
WINDOWS_ONLY(cfun_touch_folder)
/* ---- win-watchdog ---- */
WINDOWS_ONLY(cfun_console_wait)
WINDOWS_ONLY(cfun_console_inject)
WINDOWS_ONLY(cfun_exit_process)
/* ---- end win-watchdog ---- */

#endif

/* ---- win-native-desktop ---- */
/*
 * The desktop's own calls on Windows, in place of the Windows PowerShell
 * the port once started for them: the clipboard (its picture, its text)
 * and a notice when a turn ends.  POSIX keeps its programs (wl-paste,
 * xclip, osascript, notify-send); only `dib-pixels' runs everywhere, a pure
 * transform the tests check on any platform.
 *
 * The clipboard's picture is handed up as the clipboard holds it: the
 * registered "PNG" format's bytes as they are, the files an Explorer copy
 * names, or a device-independent bitmap (CF_DIBV5, else CF_DIB), which
 * `dib-pixels' turns into the pixels image/fit.janet writes as PNG with the
 * port's own deflate (image/zlib.janet).
 *
 * The notice is a notification-area balloon (Shell_NotifyIconW, NIF_INFO),
 * which Windows 10 and 11 show as a toast: a thread of its own holds a
 * message-only window and the icon until the balloon times out, is
 * clicked or closed, or a bound passes, then removes both.  Not the WinRT
 * toast API: from C that is hand-written COM vtables, an AppUserModelID
 * the toast is filed under (unregistered, Windows drops it), and an
 * apartment on the calling thread; the balloon needs shell32 alone.
 */

static uint32_t le32(const uint8_t *p) {
    return (uint32_t) p[0] | ((uint32_t) p[1] << 8) | ((uint32_t) p[2] << 16) | ((uint32_t) p[3] << 24);
}

static uint32_t le16(const uint8_t *p) {
    return (uint32_t) p[0] | ((uint32_t) p[1] << 8);
}

/* A colour mask's lowest set bit and its width. */
static void mask_shape(uint32_t mask, int *shift, int *bits) {
    *shift = 0;
    *bits = 0;
    if (!mask) return;
    while (!(mask & 1u)) { mask >>= 1; (*shift)++; }
    while (mask & 1u) { mask >>= 1; (*bits)++; }
}

/* The sample MASK picks out of V, scaled to eight bits. */
static uint8_t mask_sample(uint32_t v, uint32_t mask, int shift, int bits) {
    if (!bits) return 0;
    uint32_t s = (v & mask) >> shift;
    if (bits == 8) return (uint8_t) s;
    if (bits > 8) return (uint8_t) (s >> (bits - 8));
    return (uint8_t) ((s * 255u + ((1u << bits) - 1u) / 2u) / ((1u << bits) - 1u));
}

#define DIB_RGB 0
#define DIB_BITFIELDS 3
#define DIB_ALPHABITFIELDS 6
#define DIB_MAX_PIXELS (8000.0 * 8000.0)

/* (dib-pixels bytes) */
static Janet cfun_dib_pixels(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    JanetByteView bv = janet_getbytes(argv, 0);
    const uint8_t *b = bv.bytes;
    size_t len = (size_t) bv.len;
    if (len < 40) janet_panic("dib-pixels: shorter than a BITMAPINFOHEADER");
    uint32_t hsize = le32(b);
    if (hsize < 40 || hsize > len) janet_panicf("dib-pixels: a header of %d bytes is not one read here", (int) hsize);
    int32_t width = (int32_t) le32(b + 4);
    int32_t sheight = (int32_t) le32(b + 8);
    uint32_t bpp = le16(b + 14);
    uint32_t comp = le32(b + 16);
    uint32_t sizeimage = le32(b + 20);
    uint32_t used = le32(b + 32);
    int top_down = sheight < 0;
    int64_t height = sheight < 0 ? -(int64_t) sheight : sheight;
    if (width <= 0 || height <= 0) janet_panic("dib-pixels: no pixels");
    if ((double) width * (double) height > DIB_MAX_PIXELS)
        janet_panicf("dib-pixels: %dx%d is over the pixels one image is opened at", (int) width, (int) height);
    if (bpp != 1 && bpp != 4 && bpp != 8 && bpp != 16 && bpp != 24 && bpp != 32)
        janet_panicf("dib-pixels: %d bits a pixel is not one read here", (int) bpp);
    size_t off = hsize;
    uint32_t rmask = 0, gmask = 0, bmask = 0, amask = 0;
    if (comp == DIB_BITFIELDS || comp == DIB_ALPHABITFIELDS) {
        if (bpp != 16 && bpp != 32) janet_panic("dib-pixels: bit fields at a depth that has none");
        int count = comp == DIB_ALPHABITFIELDS ? 4 : 3;
        if (hsize >= 52) {
            rmask = le32(b + 40); gmask = le32(b + 44); bmask = le32(b + 48);
            if (hsize >= 56) amask = le32(b + 52);
            /* Some writers repeat the masks after a V4/V5 header, as a
             * BITMAPINFOHEADER's would follow it. */
            if (len >= off + 12 && le32(b + off) == rmask && le32(b + off + 4) == gmask
                && le32(b + off + 8) == bmask
                && (!sizeimage || len >= off + 12 + sizeimage))
                off += 12;
        } else {
            if (len < off + 4 * (size_t) count) janet_panic("dib-pixels: its bit fields are cut off");
            rmask = le32(b + off); gmask = le32(b + off + 4); bmask = le32(b + off + 8);
            if (count == 4) amask = le32(b + off + 12);
            off += 4 * (size_t) count;
        }
    } else if (comp == DIB_RGB) {
        if (bpp == 16) { rmask = 0x7C00; gmask = 0x03E0; bmask = 0x001F; }
        /* BI_RGB's fourth byte is "reserved"; writers put alpha there, or
         * zero, so it is taken as alpha unless every pixel's is zero. */
        if (bpp == 32) { rmask = 0x00FF0000; gmask = 0x0000FF00; bmask = 0x000000FF; amask = 0xFF000000; }
    } else {
        janet_panicf("dib-pixels: compression %d is not one read here", (int) comp);
    }
    const uint8_t *palette = NULL;
    uint32_t colours = 0;
    if (bpp <= 8) {
        colours = used ? used : (1u << bpp);
        if (colours > 256) colours = 256;
        if (len < off + 4 * (size_t) colours) janet_panic("dib-pixels: its palette is cut off");
        palette = b + off;
        off += 4 * (size_t) colours;
    }
    size_t stride = (((size_t) width * bpp + 31) / 32) * 4;
    if (len < off || (len - off) / stride < (size_t) height) janet_panic("dib-pixels: its pixels are cut off");
    int rs, rb, gs, gb, bs, bb, as, ab;
    mask_shape(rmask, &rs, &rb); mask_shape(gmask, &gs, &gb);
    mask_shape(bmask, &bs, &bb); mask_shape(amask, &as, &ab);
    /* What the alpha holds: all zero, all opaque, or a picture's. */
    int channels = 3;
    if (amask) {
        int any_set = 0, any_clear = 0;
        for (int64_t y = 0; y < height && !(any_set && any_clear); y++) {
            const uint8_t *row = b + off + (size_t) y * stride;
            for (int32_t x = 0; x < width; x++) {
                uint32_t v = bpp == 32 ? le32(row + 4 * (size_t) x) : le16(row + 2 * (size_t) x);
                uint8_t a = mask_sample(v, amask, as, ab);
                if (a) any_set = 1;
                if (a != 255) any_clear = 1;
            }
        }
        if (any_set && any_clear) channels = 4;
    }
    size_t total = (size_t) width * (size_t) height * (size_t) channels;
    JanetBuffer *out = janet_buffer((int32_t) total);
    uint8_t *d = out->data;
    for (int64_t y = 0; y < height; y++) {
        int64_t sy = top_down ? y : height - 1 - y;
        const uint8_t *row = b + off + (size_t) sy * stride;
        uint8_t *o = d + (size_t) y * (size_t) width * (size_t) channels;
        for (int32_t x = 0; x < width; x++, o += channels) {
            uint8_t r, g, bl, a = 255;
            if (bpp <= 8) {
                uint32_t bit = (uint32_t) x * bpp;
                uint32_t idx = (row[bit >> 3] >> (8 - bpp - (bit & 7))) & ((1u << bpp) - 1u);
                if (idx >= colours) idx = 0;
                bl = palette[4 * idx]; g = palette[4 * idx + 1]; r = palette[4 * idx + 2];
            } else if (bpp == 24) {
                bl = row[3 * (size_t) x]; g = row[3 * (size_t) x + 1]; r = row[3 * (size_t) x + 2];
            } else {
                uint32_t v = bpp == 32 ? le32(row + 4 * (size_t) x) : le16(row + 2 * (size_t) x);
                r = mask_sample(v, rmask, rs, rb);
                g = mask_sample(v, gmask, gs, gb);
                bl = mask_sample(v, bmask, bs, bb);
                if (channels == 4) a = mask_sample(v, amask, as, ab);
            }
            o[0] = r; o[1] = g; o[2] = bl;
            if (channels == 4) o[3] = a;
        }
    }
    out->count = (int32_t) total;
    JanetTable *t = janet_table(4);
    janet_table_put(t, janet_ckeywordv("width"), janet_wrap_integer(width));
    janet_table_put(t, janet_ckeywordv("height"), janet_wrap_integer((int32_t) height));
    janet_table_put(t, janet_ckeywordv("channels"), janet_wrap_integer(channels));
    janet_table_put(t, janet_ckeywordv("data"), janet_wrap_buffer(out));
    return janet_wrap_table(t);
}

#ifdef _WIN32

/* OpenClipboard, tried for a fifth of a second while another program has
 * it open. */
static int clipboard_open(HWND owner) {
    for (int i = 0; i < 20; i++) {
        if (OpenClipboard(owner)) return 1;
        Sleep(10);
    }
    return 0;
}

/* A message-only window to own what is put on the clipboard (with a NULL
 * owner, EmptyClipboard leaves none and SetClipboardData may refuse). */
static HWND clipboard_owner(void) {
    return CreateWindowExW(0, L"STATIC", L"", 0, 0, 0, 0, 0, HWND_MESSAGE, NULL, GetModuleHandleW(NULL), NULL);
}

/* The bytes of FORMAT's global memory as a Janet string, or nil. */
static Janet clipboard_bytes(UINT format) {
    HANDLE h = GetClipboardData(format);
    if (!h) return janet_wrap_nil();
    SIZE_T n = GlobalSize(h);
    const void *p = GlobalLock(h);
    if (!p) return janet_wrap_nil();
    Janet v = janet_stringv((const uint8_t *) p, (int32_t) n);
    GlobalUnlock(h);
    return v;
}

/* (clipboard-image) */
static Janet cfun_clipboard_image(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    UINT png = RegisterClipboardFormatW(L"PNG");
    if (!clipboard_open(NULL)) return janet_wrap_nil();
    Janet kind = janet_wrap_nil(), value = janet_wrap_nil();
    if (png && IsClipboardFormatAvailable(png)) {
        value = clipboard_bytes(png);
        kind = janet_ckeywordv("png");
    }
    if (janet_checktype(value, JANET_NIL) && IsClipboardFormatAvailable(CF_HDROP)) {
        HDROP drop = (HDROP) GetClipboardData(CF_HDROP);
        UINT count = drop ? DragQueryFileW(drop, 0xFFFFFFFF, NULL, 0) : 0;
        if (count) {
            JanetArray *paths = janet_array((int32_t) count);
            for (UINT i = 0; i < count; i++) {
                UINT n = DragQueryFileW(drop, i, NULL, 0);
                wchar_t *w = (wchar_t *) janet_smalloc(sizeof(wchar_t) * (n + 1));
                DragQueryFileW(drop, i, w, n + 1);
                janet_array_push(paths, narrow(w, (int) n));
                janet_sfree(w);
            }
            value = janet_wrap_tuple(janet_tuple_n(paths->data, paths->count));
            kind = janet_ckeywordv("files");
        }
    }
    if (janet_checktype(value, JANET_NIL)) {
        UINT formats[2] = {CF_DIBV5, CF_DIB};
        for (int i = 0; i < 2 && janet_checktype(value, JANET_NIL); i++)
            if (IsClipboardFormatAvailable(formats[i])) value = clipboard_bytes(formats[i]);
        kind = janet_ckeywordv("dib");
    }
    CloseClipboard();
    if (janet_checktype(value, JANET_NIL)) return value;
    Janet pair[2] = {kind, value};
    return janet_wrap_tuple(janet_tuple_n(pair, 2));
}

/* (clipboard-text) */
static Janet cfun_clipboard_text(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    if (!clipboard_open(NULL)) return janet_wrap_nil();
    Janet v = janet_wrap_nil();
    HANDLE h = IsClipboardFormatAvailable(CF_UNICODETEXT) ? GetClipboardData(CF_UNICODETEXT) : NULL;
    const wchar_t *w = h ? (const wchar_t *) GlobalLock(h) : NULL;
    if (w) {
        SIZE_T cap = GlobalSize(h) / sizeof(wchar_t), n = 0;
        while (n < cap && w[n]) n++;
        v = narrow(w, (int) n);
        GlobalUnlock(h);
    }
    CloseClipboard();
    return v;
}

/* Global memory holding N bytes of P (and ZEROS zero bytes after), or NULL. */
static HGLOBAL global_copy(const void *p, size_t n, size_t zeros) {
    HGLOBAL g = GlobalAlloc(GMEM_MOVEABLE, n + zeros + (n + zeros == 0));
    if (!g) return NULL;
    uint8_t *d = (uint8_t *) GlobalLock(g);
    if (!d) { GlobalFree(g); return NULL; }
    if (n) memcpy(d, p, n);
    memset(d + n, 0, zeros);
    GlobalUnlock(g);
    return g;
}

/* (clipboard-put & format bytes) */
static Janet cfun_clipboard_put(int32_t argc, Janet *argv) {
    if (argc % 2) janet_panic("clipboard-put: a format and its bytes, in pairs");
    UINT formats[16];
    HGLOBAL data[16];
    int n = argc / 2;
    if (n > 16) janet_panic("clipboard-put: at most 16 formats");
    for (int i = 0; i < n; i++) {
        Janet f = argv[2 * i];
        JanetByteView bv = janet_getbytes(argv, 2 * i + 1);
        if (janet_checktype(f, JANET_KEYWORD)) {
            const char *k = (const char *) janet_unwrap_keyword(f);
            if (!strcmp(k, "dib")) formats[i] = CF_DIB;
            else if (!strcmp(k, "dibv5")) formats[i] = CF_DIBV5;
            else if (!strcmp(k, "hdrop")) formats[i] = CF_HDROP;
            else if (!strcmp(k, "text")) formats[i] = CF_UNICODETEXT;
            else janet_panicf("clipboard-put: no format %v", f);
        } else {
            wchar_t *w = wide((const char *) janet_getstring(argv, 2 * i));
            formats[i] = RegisterClipboardFormatW(w);
            janet_sfree(w);
            if (!formats[i]) win_panic("RegisterClipboardFormatW");
        }
        if (formats[i] == CF_UNICODETEXT) {
            int units = MultiByteToWideChar(CP_UTF8, 0, (const char *) bv.bytes, bv.len, NULL, 0);
            wchar_t *w = (wchar_t *) janet_smalloc(sizeof(wchar_t) * (size_t) (units + 1));
            MultiByteToWideChar(CP_UTF8, 0, (const char *) bv.bytes, bv.len, w, units);
            data[i] = global_copy(w, sizeof(wchar_t) * (size_t) units, sizeof(wchar_t));
            janet_sfree(w);
        } else {
            data[i] = global_copy(bv.bytes, (size_t) bv.len, 0);
        }
        if (!data[i]) {
            for (int j = 0; j < i; j++) GlobalFree(data[j]);
            janet_panic("clipboard-put: out of memory");
        }
    }
    HWND owner = clipboard_owner();
    int ok = clipboard_open(owner) && EmptyClipboard();
    int i = 0;
    if (ok)
        for (; i < n; i++)
            if (!SetClipboardData(formats[i], data[i])) { ok = 0; break; }
    /* What SetClipboardData took is the system's; the rest is ours. */
    for (; i < n; i++) GlobalFree(data[i]);
    CloseClipboard();
    if (owner) DestroyWindow(owner);
    return janet_wrap_boolean(ok);
}

/* (clipboard-set-text text) */
static Janet cfun_clipboard_set_text(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    Janet pair[2] = {janet_ckeywordv("text"), argv[0]};
    janet_getbytes(argv, 0);
    return cfun_clipboard_put(2, pair);
}

/* ---- the desktop notice ---- */

#define NOTICE_CALLBACK (WM_APP + 1)
#ifndef NIN_BALLOONHIDE
#define NIN_BALLOONHIDE (WM_USER + 3)
#define NIN_BALLOONTIMEOUT (WM_USER + 4)
#define NIN_BALLOONUSERCLICK (WM_USER + 5)
#endif

typedef struct {
    volatile LONG refs;
    HANDLE ready;
    volatile LONG ok;
    DWORD ms;
    wchar_t title[64];
    wchar_t body[256];
} NoticeJob;

static void notice_release(NoticeJob *j) {
    if (InterlockedDecrement(&j->refs) == 0) {
        CloseHandle(j->ready);
        free(j);
    }
}

static LRESULT CALLBACK notice_proc(HWND h, UINT m, WPARAM w, LPARAM l) {
    switch (m) {
    case NOTICE_CALLBACK: {
        UINT ev = LOWORD(l);
        if (ev == NIN_BALLOONTIMEOUT || ev == NIN_BALLOONUSERCLICK || ev == NIN_BALLOONHIDE) DestroyWindow(h);
        return 0;
    }
    case WM_TIMER:
        DestroyWindow(h);
        return 0;
    case WM_DESTROY: {
        NOTIFYICONDATAW nid;
        memset(&nid, 0, sizeof(nid));
        nid.cbSize = sizeof(nid);
        nid.hWnd = h;
        nid.uID = 1;
        Shell_NotifyIconW(NIM_DELETE, &nid);
        PostQuitMessage(0);
        return 0;
    }
    }
    return DefWindowProcW(h, m, w, l);
}

static DWORD WINAPI notice_thread(LPVOID p) {
    NoticeJob *j = (NoticeJob *) p;
    HINSTANCE inst = GetModuleHandleW(NULL);
    WNDCLASSEXW wc;
    memset(&wc, 0, sizeof(wc));
    wc.cbSize = sizeof(wc);
    wc.lpfnWndProc = notice_proc;
    wc.hInstance = inst;
    wc.lpszClassName = L"NodecodeNotice";
    RegisterClassExW(&wc); /* a second notice finds it registered */
    HWND h = CreateWindowExW(0, L"NodecodeNotice", L"Nodecode", 0, 0, 0, 0, 0, HWND_MESSAGE, NULL, inst, NULL);
    HICON icon = NULL, own = NULL;
    BOOL ok = FALSE;
    if (h) {
        wchar_t exe[MAX_PATH];
        if (GetModuleFileNameW(NULL, exe, MAX_PATH) && ExtractIconExW(exe, 0, NULL, &own, 1) && own) icon = own;
        if (!icon) icon = LoadIconW(NULL, (LPCWSTR) IDI_INFORMATION);
        NOTIFYICONDATAW nid;
        memset(&nid, 0, sizeof(nid));
        nid.cbSize = sizeof(nid);
        nid.hWnd = h;
        nid.uID = 1;
        nid.uFlags = NIF_MESSAGE | NIF_ICON | NIF_TIP | NIF_INFO;
        nid.uCallbackMessage = NOTICE_CALLBACK;
        nid.hIcon = icon;
        wcsncpy(nid.szTip, j->title, 63);
        wcsncpy(nid.szInfoTitle, j->title, 63);
        wcsncpy(nid.szInfo, j->body, 255);
        nid.dwInfoFlags = NIIF_INFO;
        ok = Shell_NotifyIconW(NIM_ADD, &nid);
        if (ok) {
            nid.uVersion = NOTIFYICON_VERSION_4;
            Shell_NotifyIconW(NIM_SETVERSION, &nid);
            SetTimer(h, 1, j->ms, NULL);
        }
    }
    j->ok = ok ? 1 : 0;
    SetEvent(j->ready);
    if (h && ok) {
        MSG msg;
        while (GetMessageW(&msg, NULL, 0, 0) > 0) {
            TranslateMessage(&msg);
            DispatchMessageW(&msg);
        }
    } else if (h) {
        DestroyWindow(h);
    }
    if (own) DestroyIcon(own);
    notice_release(j);
    return 0;
}

/* UTF-8 S into the CAP-unit array OUT, cut short at a whole character. */
static void wide_into(wchar_t *out, size_t cap, const char *s) {
    wchar_t *w = wide(s);
    size_t n = wcslen(w);
    if (n > cap - 1) {
        n = cap - 1;
        if (n && w[n - 1] >= 0xD800 && w[n - 1] < 0xDC00) n--;
    }
    memcpy(out, w, n * sizeof(wchar_t));
    out[n] = 0;
    janet_sfree(w);
}

/* (desktop-notice title body &opt seconds) */
static Janet cfun_desktop_notice(int32_t argc, Janet *argv) {
    janet_arity(argc, 2, 3);
    const char *title = (const char *) janet_getstring(argv, 0);
    const char *body = (const char *) janet_getstring(argv, 1);
    double seconds = janet_optnumber(argv, argc, 2, 10.0);
    if (seconds < 0.1) seconds = 0.1;
    if (seconds > 600) seconds = 600;
    NoticeJob *j = (NoticeJob *) calloc(1, sizeof(NoticeJob));
    if (!j) janet_panic("desktop-notice: out of memory");
    wide_into(j->title, 64, title);
    wide_into(j->body, 256, body);
    j->ms = (DWORD) (seconds * 1000);
    j->refs = 2;
    j->ready = CreateEventW(NULL, TRUE, FALSE, NULL);
    if (!j->ready) { free(j); win_panic("CreateEventW"); }
    HANDLE t = CreateThread(NULL, 0, notice_thread, j, 0, NULL);
    if (!t) {
        CloseHandle(j->ready);
        free(j);
        win_panic("CreateThread");
    }
    CloseHandle(t);
    /* The shell answers NIM_ADD at once; five seconds is a hung one. */
    DWORD waited = WaitForSingleObject(j->ready, 5000);
    int ok = waited == WAIT_OBJECT_0 && j->ok;
    notice_release(j);
    return janet_wrap_boolean(ok);
}

#else /* not Windows */

WINDOWS_ONLY(cfun_clipboard_image)
WINDOWS_ONLY(cfun_clipboard_text)
WINDOWS_ONLY(cfun_clipboard_put)
WINDOWS_ONLY(cfun_clipboard_set_text)
WINDOWS_ONLY(cfun_desktop_notice)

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

/* Pixels (RGB or RGBA rows, WIDTH by HEIGHT) as the bytes of a PNG, by the
 * Windows Imaging Component; nil when a step fails. */
static Janet wic_png(int32_t width, int32_t height, int channels, const uint8_t *rgb) {
    Janet result = janet_wrap_nil();
    IWICImagingFactory *factory = NULL;
    IWICBitmap *source = NULL;
    IStream *stream = NULL;
    IWICBitmapEncoder *encoder = NULL;
    IWICBitmapFrameEncode *frame = NULL;
    IPropertyBag2 *props = NULL;
    UINT stride = (UINT) width * (UINT) channels;
    UINT size = stride * (UINT) height;
    uint8_t *bgr = (uint8_t *) janet_smalloc(size ? size : 1);
    for (UINT i = 0; i < size; i += (UINT) channels) {
        bgr[i] = rgb[i + 2]; bgr[i + 1] = rgb[i + 1]; bgr[i + 2] = rgb[i];
        if (channels == 4) bgr[i + 3] = rgb[i + 3];
    }
    if (FAILED(CoCreateInstance(&CLSID_WICImagingFactory, NULL, CLSCTX_INPROC_SERVER,
                                &IID_IWICImagingFactory, (void **) &factory))) goto done;
    if (FAILED(IWICImagingFactory_CreateBitmapFromMemory(factory, (UINT) width, (UINT) height,
            channels == 4 ? &GUID_WICPixelFormat32bppBGRA : &GUID_WICPixelFormat24bppBGR,
            stride, size, bgr, &source))) goto done;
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
    janet_sfree(bgr);
    return result;
}

/* (pixels-png width height channels data) -> DATA's RGB (3) or RGBA (4)
 * rows as a PNG's bytes, encoded by WIC; nil when it could not. */
static Janet cfun_pixels_png(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 4);
    int32_t width = janet_getinteger(argv, 0), height = janet_getinteger(argv, 1);
    int channels = janet_getinteger(argv, 2);
    JanetByteView data = janet_getbytes(argv, 3);
    if (width <= 0 || height <= 0 || (channels != 3 && channels != 4)
        || (int64_t) width * height * channels > INT32_MAX
        || data.len < width * height * channels) janet_panic("pixels-png: the sizes do not fit the data");
    HRESULT co = CoInitializeEx(NULL, COINIT_APARTMENTTHREADED | COINIT_DISABLE_OLE1DDE);
    Janet png = wic_png(width, height, channels, data.bytes);
    if (SUCCEEDED(co)) CoUninitialize();
    return png;
}

/* write-at (see the log, above). */
static Janet cfun_write_at(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 3);
    wchar_t *path = wide(janet_getcstring(argv, 0));
    LARGE_INTEGER offset, size;
    offset.QuadPart = (LONGLONG) janet_getnumber(argv, 1);
    JanetByteView b = janet_getbytes(argv, 2);
    HANDLE h = CreateFileW(path, GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                           NULL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
    DWORD why = h == INVALID_HANDLE_VALUE ? GetLastError() : 0;
    janet_sfree(path);
    if (!why) {
        if (GetFileSizeEx(h, &size) && size.QuadPart < offset.QuadPart) {
            CloseHandle(h);
            janet_panic("the file is shorter than it was");
        }
        BOOL ok = SetFilePointerEx(h, offset, NULL, FILE_BEGIN) && SetEndOfFile(h);
        for (DWORD done = 0, n = 0; ok && done < (DWORD) b.len; done += n)
            ok = WriteFile(h, b.bytes + done, (DWORD) b.len - done, &n, NULL);
        if (!ok) {
            why = GetLastError();
            if (SetFilePointerEx(h, offset, NULL, FILE_BEGIN)) SetEndOfFile(h);
        }
        CloseHandle(h);
    }
    if (why) {
        SetLastError(why);
        win_panic("write");
    }
    return janet_wrap_nil();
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
WINDOWS_ONLY(cfun_pixels_png)

#endif
/* ---- end win-native-proc ---- */

/* ---- win-native-rest ---- */
/*
 * What else the port reached on POSIX alone, made Windows' own:
 *   - the console's control events (Ctrl-C, Ctrl-Break, the window
 *     closing, a logoff, a shutdown), which POSIX delivers as SIGINT and
 *     SIGHUP and Janet's os/sigaction cannot catch on Windows: a handler
 *     counts them for a Janet fiber to take, and holds a closing console
 *     open until Janet says it is done (or the hold runs out);
 *   - a console line read as UTF-16 (ReadConsoleW, cooked), so typed text
 *     arrives whole whatever the code page, and a Ctrl-C during the read
 *     answers :interrupt instead of an end of input;
 *   - a file's identity (volume serial and file index), what st_dev and
 *     st_ino are on POSIX: Janet's os/stat answers an inode of 0 there;
 *   - symbolic links, which Windows makes without a privilege in
 *     Developer Mode (SYMBOLIC_LINK_FLAG_ALLOW_UNPRIVILEGED_CREATE).
 */

#ifdef _WIN32

static volatile LONG ctrl_interrupts = 0;  /* Ctrl-C and Ctrl-Break, since the last take */
static volatile LONG ctrl_ending = -1;     /* the CTRL_*_EVENT ending the console, or -1 */
static volatile LONG ctrl_armed = 0;
static volatile LONG ctrl_hold_ms = 4500;
static HANDLE ctrl_done = NULL;            /* set by console-ctrl-done */

static BOOL WINAPI ctrl_handler(DWORD event) {
    if (!ctrl_armed) return FALSE;
    switch (event) {
        case CTRL_C_EVENT:
        case CTRL_BREAK_EVENT:
            InterlockedIncrement(&ctrl_interrupts);
            return TRUE;
        case CTRL_CLOSE_EVENT:
        case CTRL_LOGOFF_EVENT:
        case CTRL_SHUTDOWN_EVENT:
            /* Windows ends the process once this returns (after about five
             * seconds in any case): hold it while Janet saves what it must. */
            InterlockedCompareExchange(&ctrl_ending, (LONG) event, -1);
            if (ctrl_done) WaitForSingleObject(ctrl_done, (DWORD) ctrl_hold_ms);
            return TRUE;
        default:
            return FALSE;
    }
}

/* (console-ctrl-arm &opt hold-ms) -> whether the handler is installed:
 * from here the console's Ctrl-C and Ctrl-Break no longer end this process
 * (console-ctrl-take reads them), and its closing waits up to HOLD-MS
 * (4500) for console-ctrl-done. */
static Janet cfun_console_ctrl_arm(int32_t argc, Janet *argv) {
    janet_arity(argc, 0, 1);
    if (argc > 0 && !janet_checktype(argv[0], JANET_NIL)) {
        int32_t ms = janet_getinteger(argv, 0);
        InterlockedExchange(&ctrl_hold_ms, ms < 0 ? 0 : ms);
    }
    if (!ctrl_done) ctrl_done = CreateEventW(NULL, TRUE, FALSE, NULL);
    ResetEvent(ctrl_done);
    if (InterlockedExchange(&ctrl_armed, 1)) return janet_wrap_true();
    InterlockedExchange(&ctrl_ending, -1);
    InterlockedExchange(&ctrl_interrupts, 0);
    if (!SetConsoleCtrlHandler(ctrl_handler, TRUE)) {
        InterlockedExchange(&ctrl_armed, 0);
        return janet_wrap_false();
    }
    return janet_wrap_true();
}

/* (console-ctrl-disarm): the console's control events end this process
 * again, as they do by default; what was not taken is dropped. */
static Janet cfun_console_ctrl_disarm(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    if (InterlockedExchange(&ctrl_armed, 0)) SetConsoleCtrlHandler(ctrl_handler, FALSE);
    InterlockedExchange(&ctrl_interrupts, 0);
    if (ctrl_done) SetEvent(ctrl_done);
    return janet_wrap_nil();
}

/* (console-ctrl-take) -> what came since the last take: a tuple of
 * :interrupt (one for each Ctrl-C or Ctrl-Break), then :close, :logoff or
 * :shutdown when the console is ending (that one stays: every later take
 * answers it again). */
static Janet cfun_console_ctrl_take(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    LONG n = InterlockedExchange(&ctrl_interrupts, 0);
    if (n > 64) n = 64;
    LONG ending = ctrl_ending;
    Janet out[65];
    int32_t count = 0;
    for (LONG i = 0; i < n; i++) out[count++] = janet_ckeywordv("interrupt");
    if (ending == CTRL_CLOSE_EVENT) out[count++] = janet_ckeywordv("close");
    else if (ending == CTRL_LOGOFF_EVENT) out[count++] = janet_ckeywordv("logoff");
    else if (ending == CTRL_SHUTDOWN_EVENT) out[count++] = janet_ckeywordv("shutdown");
    return janet_wrap_tuple(janet_tuple_n(out, count));
}

/* (console-ctrl-done): what a closing console waited for is done; Windows
 * may end the process now. */
static Janet cfun_console_ctrl_done(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    if (ctrl_done) SetEvent(ctrl_done);
    return janet_wrap_nil();
}

/* (console-read-line) -> one line typed at the console (cooked: echoed,
 * edited by the console), as UTF-8 without its line ending; :interrupt when
 * a Ctrl-C cut the read short; nil at the end of input (Ctrl-Z, a closed
 * console) or when standard input is no console.  Blocks: a reader
 * thread's call. */
static Janet cfun_console_read_line(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    HANDLE h = GetStdHandle(STD_INPUT_HANDLE);
    DWORD mode = 0;
    if (h == NULL || h == INVALID_HANDLE_VALUE || !GetConsoleMode(h, &mode)) return janet_wrap_nil();
    wchar_t chunk[1024];
    wchar_t *line = NULL;
    size_t len = 0, cap = 0;
    for (;;) {
        DWORD got = 0;
        SetLastError(0);
        BOOL ok = ReadConsoleW(h, chunk, 1024, &got, NULL);
        DWORD err = GetLastError();
        if (!ok || got == 0) {
            free(line);
            /* A cooked read Ctrl-C ends answers ERROR_OPERATION_ABORTED, or
             * success with nothing read (no cooked read is otherwise empty). */
            if ((ok && got == 0) || err == ERROR_OPERATION_ABORTED) return janet_ckeywordv("interrupt");
            return janet_wrap_nil();
        }
        if (len + got > cap) {
            cap = (len + got) * 2;
            wchar_t *grown = (wchar_t *) realloc(line, cap * sizeof(wchar_t));
            if (!grown) { free(line); janet_panic("out of memory"); }
            line = grown;
        }
        memcpy(line + len, chunk, got * sizeof(wchar_t));
        len += got;
        if (line[len - 1] == L'\n') break;
    }
    /* Ctrl-Z at the line's start is the console's end of input. */
    if (len > 0 && line[0] == 0x1A) { free(line); return janet_wrap_nil(); }
    while (len > 0 && (line[len - 1] == L'\n' || line[len - 1] == L'\r')) len--;
    Janet s = narrow(line, (int) len);
    free(line);
    return s;
}

/* (file-id path) -> "VOLUME:INDEX", the identity of the file or folder at
 * PATH, links followed (GetFileInformationByHandle); nil when nothing is
 * there.  Two names of one file answer the same. */
static Janet cfun_file_id(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    wchar_t *path = wide((const char *) janet_getstring(argv, 0));
    HANDLE h = CreateFileW(path, 0, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL,
                           OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, NULL);
    janet_sfree(path);
    if (h == INVALID_HANDLE_VALUE) return janet_wrap_nil();
    BY_HANDLE_FILE_INFORMATION info;
    BOOL ok = GetFileInformationByHandle(h, &info);
    CloseHandle(h);
    if (!ok) return janet_wrap_nil();
    char buf[64];
    snprintf(buf, sizeof(buf), "%lx:%lx%08lx", (unsigned long) info.dwVolumeSerialNumber,
             (unsigned long) info.nFileIndexHigh, (unsigned long) info.nFileIndexLow);
    return janet_cstringv(buf);
}

#ifndef SYMBOLIC_LINK_FLAG_DIRECTORY
#define SYMBOLIC_LINK_FLAG_DIRECTORY 0x1
#endif
#ifndef SYMBOLIC_LINK_FLAG_ALLOW_UNPRIVILEGED_CREATE
#define SYMBOLIC_LINK_FLAG_ALLOW_UNPRIVILEGED_CREATE 0x2
#endif

/* (symlink-create link target &opt folder) -> true once a symbolic link at
 * LINK names TARGET (a folder's link with FOLDER), nil when Windows grants
 * no link here (no privilege: Developer Mode off and not elevated, or a
 * file system without links).  TARGET is kept as given, relative or not. */
static Janet cfun_symlink_create(int32_t argc, Janet *argv) {
    janet_arity(argc, 2, 3);
    int folder = argc > 2 && janet_truthy(argv[2]);
    wchar_t *link = wide((const char *) janet_getstring(argv, 0));
    wchar_t *target = wide((const char *) janet_getstring(argv, 1));
    for (wchar_t *p = target; *p; p++) if (*p == L'/') *p = L'\\';
    DWORD flags = folder ? SYMBOLIC_LINK_FLAG_DIRECTORY : 0;
    BOOL ok = CreateSymbolicLinkW(link, target, flags | SYMBOLIC_LINK_FLAG_ALLOW_UNPRIVILEGED_CREATE);
    DWORD err = ok ? 0 : GetLastError();
    /* Before Windows 10 1703 the unprivileged flag is itself refused. */
    if (!ok && err == ERROR_INVALID_PARAMETER) {
        ok = CreateSymbolicLinkW(link, target, flags);
        err = ok ? 0 : GetLastError();
    }
    /* Only a link that is there counts (wine's CreateSymbolicLinkW answers
     * success and makes nothing). */
    DWORD attrs = ok ? GetFileAttributesW(link) : INVALID_FILE_ATTRIBUTES;
    janet_sfree(link);
    janet_sfree(target);
    if (ok) {
        if (attrs != INVALID_FILE_ATTRIBUTES && (attrs & FILE_ATTRIBUTE_REPARSE_POINT)) return janet_wrap_true();
        return janet_wrap_nil();
    }
    if (err == ERROR_PRIVILEGE_NOT_HELD || err == ERROR_NOT_SUPPORTED || err == ERROR_INVALID_FUNCTION)
        return janet_wrap_nil();
    SetLastError(err);
    win_panic("symbolic link");
    return janet_wrap_nil();
}

/* (os-version) -> "MAJOR.MINOR.BUILD" of the running Windows, as the
 * kernel reports it (RtlGetVersion: GetVersionEx answers what the
 * executable's manifest claims instead); nil when it cannot. */
static Janet cfun_os_version(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    typedef LONG (WINAPI *RtlGetVersionFn)(OSVERSIONINFOW *);
    HMODULE ntdll = GetModuleHandleW(L"ntdll.dll");
    RtlGetVersionFn get = ntdll ? (RtlGetVersionFn)(void *) GetProcAddress(ntdll, "RtlGetVersion") : NULL;
    OSVERSIONINFOW v;
    memset(&v, 0, sizeof(v));
    v.dwOSVersionInfoSize = sizeof(v);
    if (!get || get(&v) != 0) return janet_wrap_nil();
    char buf[64];
    snprintf(buf, sizeof(buf), "%lu.%lu.%lu", (unsigned long) v.dwMajorVersion,
             (unsigned long) v.dwMinorVersion, (unsigned long) v.dwBuildNumber);
    return janet_cstringv(buf);
}

#else /* POSIX */

/* (file-id path) -> "DEV:INO" from stat(2), links followed; nil when
 * nothing is there. */
static Janet cfun_file_id(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    struct stat st;
    if (stat((const char *) janet_getstring(argv, 0), &st) != 0) return janet_wrap_nil();
    char buf[64];
    snprintf(buf, sizeof(buf), "%llx:%llx", (unsigned long long) st.st_dev, (unsigned long long) st.st_ino);
    return janet_cstringv(buf);
}

WINDOWS_ONLY(cfun_console_ctrl_arm)
WINDOWS_ONLY(cfun_console_ctrl_disarm)
WINDOWS_ONLY(cfun_console_ctrl_take)
WINDOWS_ONLY(cfun_console_ctrl_done)
WINDOWS_ONLY(cfun_console_read_line)
WINDOWS_ONLY(cfun_symlink_create)
WINDOWS_ONLY(cfun_os_version)

#endif
/* ---- end win-native-rest ---- */
/* ---- win-native-private ---- */
/*
 * What POSIX's 0600 and 0700 are on Windows, and the per-user folders:
 *   - owner-only: a protected DACL (nothing inherited from the folder
 *     above) of one ACE, full control for the user this process runs as.
 *     As with 0600, no one else is named -- not Administrators, not
 *     SYSTEM -- though an administrator can still take ownership, as root
 *     can still read a 0600 file.  A folder's ACE is inherited by what is
 *     made in it (0700 with every file below it owner-only too).
 *   - owner-only?: whether PATH's DACL is exactly that (the tests' check).
 *   - known-folder: SHGetKnownFolderPath for the profile, LocalAppData and
 *     RoamingAppData, which HOME and the XDG roots stand for elsewhere.
 *   - temp-path: GetTempPathW, the user's temporary folder.
 */

#ifdef _WIN32
#include <aclapi.h>
#include <shlobj.h>

/* The SID of the user this process runs as, in a buffer the caller frees
 * with janet_sfree; NULL when the token cannot say. */
static TOKEN_USER *current_user(void) {
    HANDLE token = NULL;
    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &token)) return NULL;
    DWORD size = 0;
    GetTokenInformation(token, TokenUser, NULL, 0, &size);
    TOKEN_USER *user = size ? (TOKEN_USER *) janet_smalloc(size) : NULL;
    if (!user || !GetTokenInformation(token, TokenUser, user, size, &size)) {
        if (user) janet_sfree(user);
        user = NULL;
    }
    CloseHandle(token);
    return user;
}

/* (owner-only path &opt folder) -> whether PATH now admits its user alone */
static Janet cfun_owner_only(int32_t argc, Janet *argv) {
    janet_arity(argc, 1, 2);
    int folder = argc > 1 && janet_truthy(argv[1]);
    TOKEN_USER *user = current_user();
    if (!user) return janet_wrap_false();
    EXPLICIT_ACCESSW ea;
    memset(&ea, 0, sizeof(ea));
    /* FILE_ALL_ACCESS, not GENERIC_ALL: an inheritable ACE of generic
     * rights is split by Windows into two (the folder's own, mapped, and
     * an inherit-only one). */
    ea.grfAccessPermissions = FILE_ALL_ACCESS;
    ea.grfAccessMode = SET_ACCESS;
    ea.grfInheritance = folder ? (OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE) : NO_INHERITANCE;
    ea.Trustee.TrusteeForm = TRUSTEE_IS_SID;
    ea.Trustee.TrusteeType = TRUSTEE_IS_USER;
    ea.Trustee.ptstrName = (LPWSTR) user->User.Sid;
    PACL acl = NULL;
    DWORD err = SetEntriesInAclW(1, &ea, NULL, &acl);
    if (err != ERROR_SUCCESS) { janet_sfree(user); return janet_wrap_false(); }
    wchar_t *path = wide((const char *) janet_getstring(argv, 0));
    err = SetNamedSecurityInfoW(path, SE_FILE_OBJECT,
                                DACL_SECURITY_INFORMATION | PROTECTED_DACL_SECURITY_INFORMATION,
                                NULL, NULL, acl, NULL);
    janet_sfree(path);
    LocalFree(acl);
    janet_sfree(user);
    return janet_wrap_boolean(err == ERROR_SUCCESS);
}

/* (owner-only? path) -> whether PATH's DACL is protected and holds only
 * allowing ACEs, for this process's user; nil when it cannot be read */
static Janet cfun_owner_only_p(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    wchar_t *path = wide((const char *) janet_getstring(argv, 0));
    PACL dacl = NULL;
    PSECURITY_DESCRIPTOR sd = NULL;
    DWORD err = GetNamedSecurityInfoW(path, SE_FILE_OBJECT, DACL_SECURITY_INFORMATION,
                                      NULL, NULL, &dacl, NULL, &sd);
    janet_sfree(path);
    if (err != ERROR_SUCCESS || !sd) return janet_wrap_nil();
    SECURITY_DESCRIPTOR_CONTROL control = 0;
    DWORD revision = 0;
    int ok = GetSecurityDescriptorControl(sd, &control, &revision) && (control & SE_DACL_PROTECTED)
             && dacl && dacl->AceCount >= 1;
    if (ok) {
        /* Every ACE allows this user: one, or a folder's own and its
         * inherit-only twin, as Windows splits generic rights. */
        TOKEN_USER *user = current_user();
        ok = user != NULL;
        for (DWORD i = 0; ok && i < dacl->AceCount; i++) {
            ACCESS_ALLOWED_ACE *ace = NULL;
            ok = GetAce(dacl, i, (LPVOID *) &ace) && ace->Header.AceType == ACCESS_ALLOWED_ACE_TYPE
                 && EqualSid((PSID) &ace->SidStart, user->User.Sid);
        }
        if (user) janet_sfree(user);
    }
    LocalFree(sd);
    return janet_wrap_boolean(ok);
}

/* (known-folder which) -> :profile, :local-app-data or :roaming-app-data's
 * path (SHGetKnownFolderPath), or nil */
static Janet cfun_known_folder(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    const KNOWNFOLDERID *id;
    if (janet_keyeq(argv[0], "profile")) id = &FOLDERID_Profile;
    else if (janet_keyeq(argv[0], "local-app-data")) id = &FOLDERID_LocalAppData;
    else if (janet_keyeq(argv[0], "roaming-app-data")) id = &FOLDERID_RoamingAppData;
    else janet_panicf("expected :profile, :local-app-data or :roaming-app-data, got %v", argv[0]);
    PWSTR p = NULL;
    if (SHGetKnownFolderPath(id, 0, NULL, &p) != S_OK || !p) {
        if (p) CoTaskMemFree(p);
        return janet_wrap_nil();
    }
    Janet out = narrow(p, (int) wcslen(p));
    CoTaskMemFree(p);
    return out;
}

/* (temp-path) -> the user's temporary folder (GetTempPathW), no trailing
 * separator */
static Janet cfun_temp_path(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    wchar_t buf[MAX_PATH + 2];
    DWORD n = GetTempPathW(MAX_PATH + 1, buf);
    if (n == 0 || n > MAX_PATH + 1) return janet_wrap_nil();
    while (n > 3 && (buf[n - 1] == L'\\' || buf[n - 1] == L'/')) n--;
    return narrow(buf, (int) n);
}

#else /* POSIX */

WINDOWS_ONLY(cfun_owner_only)
WINDOWS_ONLY(cfun_owner_only_p)
WINDOWS_ONLY(cfun_known_folder)
WINDOWS_ONLY(cfun_temp_path)

#endif
/* ---- end win-native-private ---- */

/* ---- win-native-sandbox ---- */
/*
 * The isolated eval worker's bound and the --sandbox jail, Windows' own:
 *   - job-confine: this process put in a job object of its own with a
 *     committed-memory limit (what `ulimit -v` bounds on POSIX), the UI
 *     limits (no clipboard, desktops, display settings, global atoms, other
 *     processes' USER handles, system parameters, logoff), its children
 *     held in the job and ended with it.  The worker confines itself before
 *     it reads a form, so nothing it is asked to evaluate runs unbound, and
 *     its job cannot be left (no breakaway).
 *   - acl-set and acl-sids: a jail's grants and denials on files, as
 *     explicit ACEs for one SID (SetEntriesInAclW), inheritable on a folder;
 *   - jail-run: a command started under a restricted token (CreateRestricted-
 *     Token: every privilege but change-notify dropped, and the restricting
 *     SIDs the jail's own, Everyone, Users, RESTRICTED and the logon
 *     session), so beside the account's own access every file it opens must
 *     also be granted to one of those -- the account's profile, granted to
 *     the account alone, is closed to it but where the jail's SID is given
 *     access; waited for, its exit code answered.
 */

#ifdef _WIN32
#include <aclapi.h>
#include <sddl.h>

/* (job-confine memory-mb) -> true once this process runs in a job of its
 * own bound to MEMORY-MB megabytes of committed memory, with the UI limits */
static Janet cfun_job_confine(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    double mb = janet_getnumber(argv, 0);
    HANDLE job = CreateJobObjectW(NULL, NULL);
    if (!job) win_panic("job object");
    JOBOBJECT_EXTENDED_LIMIT_INFORMATION lim;
    memset(&lim, 0, sizeof(lim));
    lim.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE |
                                           JOB_OBJECT_LIMIT_DIE_ON_UNHANDLED_EXCEPTION;
    if (mb > 0) {
        lim.BasicLimitInformation.LimitFlags |= JOB_OBJECT_LIMIT_PROCESS_MEMORY | JOB_OBJECT_LIMIT_JOB_MEMORY;
        lim.ProcessMemoryLimit = (SIZE_T)(mb * 1024.0 * 1024.0);
        lim.JobMemoryLimit = (SIZE_T)(mb * 1024.0 * 1024.0);
    }
    JOBOBJECT_BASIC_UI_RESTRICTIONS ui;
    ui.UIRestrictionsClass = JOB_OBJECT_UILIMIT_READCLIPBOARD | JOB_OBJECT_UILIMIT_WRITECLIPBOARD |
                             JOB_OBJECT_UILIMIT_DESKTOP | JOB_OBJECT_UILIMIT_DISPLAYSETTINGS |
                             JOB_OBJECT_UILIMIT_EXITWINDOWS | JOB_OBJECT_UILIMIT_GLOBALATOMS |
                             JOB_OBJECT_UILIMIT_HANDLES | JOB_OBJECT_UILIMIT_SYSTEMPARAMETERS;
    if (!SetInformationJobObject(job, JobObjectExtendedLimitInformation, &lim, sizeof(lim)) ||
        !SetInformationJobObject(job, JobObjectBasicUIRestrictions, &ui, sizeof(ui))) {
        DWORD e = GetLastError();
        CloseHandle(job);
        SetLastError(e);
        win_panic("job limits");
    }
    if (!AssignProcessToJobObject(job, GetCurrentProcess())) {
        DWORD e = GetLastError();
        CloseHandle(job);
        SetLastError(e);
        win_panic("job confine");
    }
    /* The handle is kept for the life of the process: the job closes, and
     * whatever this process started with it, when it exits. */
    return janet_wrap_true();
}

/* The access each mode stands for, and whether it denies. */
static int acl_mode(Janet kw, DWORD *mask, ACCESS_MODE *mode) {
    if (janet_keyeq(kw, "read")) {
        *mask = FILE_GENERIC_READ | FILE_GENERIC_EXECUTE; *mode = GRANT_ACCESS;
    } else if (janet_keyeq(kw, "modify")) {
        *mask = FILE_GENERIC_READ | FILE_GENERIC_WRITE | FILE_GENERIC_EXECUTE | DELETE; *mode = GRANT_ACCESS;
    } else if (janet_keyeq(kw, "deny-read")) {
        *mask = FILE_READ_DATA | FILE_EXECUTE | FILE_READ_EA; *mode = DENY_ACCESS;
    } else if (janet_keyeq(kw, "deny-write")) {
        *mask = FILE_WRITE_DATA | FILE_APPEND_DATA | FILE_WRITE_EA | FILE_WRITE_ATTRIBUTES |
                DELETE | FILE_DELETE_CHILD | WRITE_DAC | WRITE_OWNER;
        *mode = DENY_ACCESS;
    } else {
        return 0;
    }
    return 1;
}

/* (acl-set path sid modes): PATH's explicit entries for SID (an S-1-...
 * string) replaced by MODES, a list of :read, :modify, :deny-read and
 * :deny-write; inherited by what a folder holds.  An empty MODES only
 * removes them. */
static Janet cfun_acl_set(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 3);
    wchar_t *path = wide((const char *) janet_getstring(argv, 0));
    wchar_t *sid_text = wide((const char *) janet_getstring(argv, 1));
    JanetView modes = janet_getindexed(argv, 2);
    PSID sid = NULL;
    if (!ConvertStringSidToSidW(sid_text, &sid)) {
        janet_sfree(path); janet_sfree(sid_text);
        win_panic("SID");
    }
    janet_sfree(sid_text);
    DWORD attrs = GetFileAttributesW(path);
    if (attrs == INVALID_FILE_ATTRIBUTES) { LocalFree(sid); janet_sfree(path); win_panic("acl path"); }
    DWORD inherit = (attrs & FILE_ATTRIBUTE_DIRECTORY) ? SUB_CONTAINERS_AND_OBJECTS_INHERIT : NO_INHERITANCE;
    EXPLICIT_ACCESSW ea[8];
    int n = 0;
    memset(ea, 0, sizeof(ea));
    ea[n].grfAccessMode = REVOKE_ACCESS;
    ea[n].Trustee.TrusteeForm = TRUSTEE_IS_SID;
    ea[n].Trustee.TrusteeType = TRUSTEE_IS_UNKNOWN;
    ea[n].Trustee.ptstrName = (LPWSTR) sid;
    n++;
    for (int32_t i = 0; i < modes.len && n < 8; i++) {
        DWORD mask; ACCESS_MODE mode;
        if (!acl_mode(modes.items[i], &mask, &mode)) {
            LocalFree(sid); janet_sfree(path);
            janet_panicf("expected :read, :modify, :deny-read or :deny-write, got %v", modes.items[i]);
        }
        ea[n].grfAccessPermissions = mask;
        ea[n].grfAccessMode = mode;
        ea[n].grfInheritance = inherit;
        ea[n].Trustee.TrusteeForm = TRUSTEE_IS_SID;
        ea[n].Trustee.TrusteeType = TRUSTEE_IS_UNKNOWN;
        ea[n].Trustee.ptstrName = (LPWSTR) sid;
        n++;
    }
    PACL old = NULL, revoked = NULL, fresh = NULL;
    PSECURITY_DESCRIPTOR sd = NULL;
    DWORD r = GetNamedSecurityInfoW(path, SE_FILE_OBJECT, DACL_SECURITY_INFORMATION, NULL, NULL, &old, NULL, &sd);
    /* The revoke first, on its own: SetEntriesInAclW would merge a grant
     * into the entries it is meant to replace. */
    if (r == ERROR_SUCCESS) r = SetEntriesInAclW(1, ea, old, &revoked);
    if (r == ERROR_SUCCESS) r = n > 1 ? SetEntriesInAclW((ULONG)(n - 1), ea + 1, revoked, &fresh) : ERROR_SUCCESS;
    if (r == ERROR_SUCCESS)
        r = SetNamedSecurityInfoW(path, SE_FILE_OBJECT, DACL_SECURITY_INFORMATION, NULL, NULL,
                                  fresh ? fresh : revoked, NULL);
    if (fresh) LocalFree(fresh);
    if (revoked) LocalFree(revoked);
    if (sd) LocalFree(sd);
    LocalFree(sid);
    janet_sfree(path);
    if (r != ERROR_SUCCESS) { SetLastError(r); win_panic("acl"); }
    return janet_wrap_nil();
}

/* (acl-sids path) -> PATH's DACL entries as [kind sid mask inherited], kind
 * :allow or :deny; nil when it has none to read */
static Janet cfun_acl_sids(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    wchar_t *path = wide((const char *) janet_getstring(argv, 0));
    PACL dacl = NULL;
    PSECURITY_DESCRIPTOR sd = NULL;
    DWORD r = GetNamedSecurityInfoW(path, SE_FILE_OBJECT, DACL_SECURITY_INFORMATION, NULL, NULL, &dacl, NULL, &sd);
    janet_sfree(path);
    if (r != ERROR_SUCCESS || !dacl) { if (sd) LocalFree(sd); return janet_wrap_nil(); }
    JanetArray *out = janet_array(dacl->AceCount);
    for (DWORD i = 0; i < dacl->AceCount; i++) {
        ACE_HEADER *h = NULL;
        if (!GetAce(dacl, i, (LPVOID *) &h)) continue;
        PSID sid; DWORD mask; const char *kind;
        if (h->AceType == ACCESS_ALLOWED_ACE_TYPE) {
            ACCESS_ALLOWED_ACE *a = (ACCESS_ALLOWED_ACE *) h; sid = &a->SidStart; mask = a->Mask; kind = "allow";
        } else if (h->AceType == ACCESS_DENIED_ACE_TYPE) {
            ACCESS_DENIED_ACE *a = (ACCESS_DENIED_ACE *) h; sid = &a->SidStart; mask = a->Mask; kind = "deny";
        } else continue;
        wchar_t *text = NULL;
        if (!ConvertSidToStringSidW(sid, &text)) continue;
        Janet row[4] = {janet_ckeywordv(kind), narrow(text, (int) wcslen(text)),
                        janet_wrap_number((double) mask),
                        janet_wrap_boolean((h->AceFlags & INHERITED_ACE) != 0)};
        LocalFree(text);
        janet_array_push(out, janet_wrap_tuple(janet_tuple_n(row, 4)));
    }
    LocalFree(sd);
    return janet_wrap_array(out);
}

/* A command line from ARGV, quoted as CommandLineToArgvW and the C runtime
 * read it back. */
static void push_quoted(JanetBuffer *b, const char *arg) {
    if (*arg && !strpbrk(arg, " \t\n\v\"")) { janet_buffer_push_cstring(b, arg); return; }
    janet_buffer_push_u8(b, '"');
    for (const char *p = arg;; p++) {
        int slashes = 0;
        while (*p == '\\') { p++; slashes++; }
        if (!*p) { for (int i = 0; i < slashes * 2; i++) janet_buffer_push_u8(b, '\\'); break; }
        if (*p == '"') { for (int i = 0; i < slashes * 2 + 1; i++) janet_buffer_push_u8(b, '\\'); }
        else { for (int i = 0; i < slashes; i++) janet_buffer_push_u8(b, '\\'); }
        janet_buffer_push_u8(b, (uint8_t) *p);
    }
    janet_buffer_push_u8(b, '"');
}

/* (jail-run argv env jail-sid) -> the exit code of ARGV, run under this
 * process's token restricted (no privilege but change-notify; restricting
 * SIDs JAIL-SID, Everyone, Users, RESTRICTED and the logon session) with ENV
 * (a table of strings) as its whole environment and this process's standard
 * handles; waits for it. */
static Janet cfun_jail_run(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 3);
    JanetView args = janet_getindexed(argv, 0);
    JanetDictView env = janet_getdictionary(argv, 1);
    const char *jail_sid = (const char *) janet_getstring(argv, 2);
    if (args.len < 1) janet_panic("jail-run: no command");
    JanetBuffer *line = janet_buffer(256);
    for (int32_t i = 0; i < args.len; i++) {
        if (i) janet_buffer_push_u8(line, ' ');
        push_quoted(line, (const char *) janet_getstring(args.items, i));
    }
    janet_buffer_push_u8(line, 0);
    JanetBuffer *block = janet_buffer(1024);
    for (int32_t i = 0; i < env.cap; i++) {
        const JanetKV *kv = env.kvs + i;
        if (!janet_checktype(kv->key, JANET_STRING) || !janet_checktype(kv->value, JANET_STRING)) continue;
        janet_buffer_push_string(block, janet_unwrap_string(kv->key));
        janet_buffer_push_u8(block, '=');
        janet_buffer_push_string(block, janet_unwrap_string(kv->value));
        janet_buffer_push_u8(block, 0);
    }
    janet_buffer_push_u8(block, 0);
    janet_buffer_push_u8(block, 0);
    /* The block as UTF-16, NULs and all. */
    int wn = MultiByteToWideChar(CP_UTF8, 0, (const char *) block->data, block->count, NULL, 0);
    wchar_t *wenv = (wchar_t *) janet_smalloc(sizeof(wchar_t) * (size_t)(wn + 1));
    MultiByteToWideChar(CP_UTF8, 0, (const char *) block->data, block->count, wenv, wn);
    wchar_t *cmd = wide((const char *) line->data);

    HANDLE self = NULL, restricted = NULL;
    PSID sids[5] = {NULL, NULL, NULL, NULL, NULL};
    BYTE groups_buf[8192];
    TOKEN_GROUPS *groups = (TOKEN_GROUPS *) groups_buf;
    DWORD got = 0, code = 0;
    const char *failed = NULL;
    int nsids = 0;
    PACL dacl = NULL;
    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_DUPLICATE | TOKEN_QUERY | TOKEN_ASSIGN_PRIMARY |
                          TOKEN_ADJUST_DEFAULT | TOKEN_ADJUST_SESSIONID, &self)) { failed = "token"; goto done; }
    wchar_t *wsid = wide(jail_sid);
    BOOL sid_ok = ConvertStringSidToSidW(wsid, &sids[nsids]);
    janet_sfree(wsid);
    if (!sid_ok) { failed = "jail SID"; goto done; }
    nsids++;
    if (!ConvertStringSidToSidW(L"S-1-1-0", &sids[nsids++]) ||      /* Everyone */
        !ConvertStringSidToSidW(L"S-1-5-32-545", &sids[nsids++]) || /* Users */
        !ConvertStringSidToSidW(L"S-1-5-12", &sids[nsids++])) {     /* RESTRICTED */
        failed = "well-known SIDs"; goto done;
    }
    SID_AND_ATTRIBUTES restrict_to[5];
    memset(restrict_to, 0, sizeof(restrict_to));
    for (int i = 0; i < nsids; i++) restrict_to[i].Sid = sids[i];
    int count = nsids;
    if (GetTokenInformation(self, TokenGroups, groups, sizeof(groups_buf), &got)) {
        for (DWORD i = 0; i < groups->GroupCount; i++)
            if (groups->Groups[i].Attributes & SE_GROUP_LOGON_ID) {
                restrict_to[count++].Sid = groups->Groups[i].Sid;
                break;
            }
    }
    if (!CreateRestrictedToken(self, DISABLE_MAX_PRIVILEGE, 0, NULL, 0, NULL, (DWORD) count, restrict_to,
                               &restricted)) { failed = "restricted token"; goto done; }
    /* What the jailed process makes without an inherited ACL -- its own
     * process, its events -- it may open again: the default DACL grants the
     * account, SYSTEM, RESTRICTED and the jail. */
    {
        BYTE user_buf[256];
        TOKEN_USER *user = (TOKEN_USER *) user_buf;
        PSID system = NULL;
        if (GetTokenInformation(self, TokenUser, user, sizeof(user_buf), &got) &&
            ConvertStringSidToSidW(L"S-1-5-18", &system)) {
            EXPLICIT_ACCESSW ea[4];
            PSID who[4] = {user->User.Sid, system, sids[3], sids[0]};
            memset(ea, 0, sizeof(ea));
            for (int i = 0; i < 4; i++) {
                ea[i].grfAccessPermissions = GENERIC_ALL;
                ea[i].grfAccessMode = SET_ACCESS;
                ea[i].Trustee.TrusteeForm = TRUSTEE_IS_SID;
                ea[i].Trustee.ptstrName = (LPWSTR) who[i];
            }
            if (SetEntriesInAclW(4, ea, NULL, &dacl) == ERROR_SUCCESS) {
                TOKEN_DEFAULT_DACL dd;
                dd.DefaultDacl = dacl;
                SetTokenInformation(restricted, TokenDefaultDacl, &dd, sizeof(dd));
            }
            LocalFree(system);
        }
    }
    {
        SECURITY_DESCRIPTOR psd;
        SECURITY_ATTRIBUTES sa = {sizeof(sa), NULL, FALSE};
        if (dacl && InitializeSecurityDescriptor(&psd, SECURITY_DESCRIPTOR_REVISION) &&
            SetSecurityDescriptorDacl(&psd, TRUE, dacl, FALSE))
            sa.lpSecurityDescriptor = &psd;
        STARTUPINFOW si;
        PROCESS_INFORMATION pi;
        memset(&si, 0, sizeof(si));
        si.cb = sizeof(si);
        si.dwFlags = STARTF_USESTDHANDLES;
        si.hStdInput = GetStdHandle(STD_INPUT_HANDLE);
        si.hStdOutput = GetStdHandle(STD_OUTPUT_HANDLE);
        si.hStdError = GetStdHandle(STD_ERROR_HANDLE);
        HANDLE std[3] = {si.hStdInput, si.hStdOutput, si.hStdError};
        for (int i = 0; i < 3; i++)
            if (std[i] && std[i] != INVALID_HANDLE_VALUE) SetHandleInformation(std[i], HANDLE_FLAG_INHERIT, HANDLE_FLAG_INHERIT);
        if (!CreateProcessAsUserW(restricted, NULL, cmd, sa.lpSecurityDescriptor ? &sa : NULL,
                                  sa.lpSecurityDescriptor ? &sa : NULL, TRUE,
                                  CREATE_UNICODE_ENVIRONMENT | CREATE_NO_WINDOW, wenv, NULL, &si, &pi)) {
            failed = "start the jailed command";
            goto done;
        }
        CloseHandle(pi.hThread);
        WaitForSingleObject(pi.hProcess, INFINITE);
        GetExitCodeProcess(pi.hProcess, &code);
        CloseHandle(pi.hProcess);
    }
done:;
    DWORD err = GetLastError();
    if (dacl) LocalFree(dacl);
    for (int i = 0; i < nsids; i++) if (sids[i]) LocalFree(sids[i]);
    if (restricted) CloseHandle(restricted);
    if (self) CloseHandle(self);
    janet_sfree(cmd);
    janet_sfree(wenv);
    if (failed) { SetLastError(err); win_panic(failed); }
    return janet_wrap_number((double) code);
}

#else /* POSIX */

WINDOWS_ONLY(cfun_job_confine)
WINDOWS_ONLY(cfun_acl_set)
WINDOWS_ONLY(cfun_acl_sids)
WINDOWS_ONLY(cfun_jail_run)

#endif
/* ---- end win-native-sandbox ---- */

/* ---- win-native-service ---- */
/*
 * The background gateway on Windows: what systemd's user unit is on Linux
 * and a LaunchAgent on macOS, a per-user Task Scheduler task (the Task
 * Scheduler 2.0 COM API, ITaskService -- no schtasks.exe, no admin): it is
 * registered from its XML definition, runs at the user's logon with the
 * user's own interactive token at least privilege, and is asked its state,
 * run, stopped and deleted here.  Beside it, the named event a `gateway
 * stop' sets and the serving organism waits on (Windows has no SIGTERM),
 * and the console a task's process is given, which the gateway lets go of
 * for its log.
 */

#ifdef _WIN32

static int task_com_up(void) {
    HRESULT co = CoInitializeEx(NULL, COINIT_APARTMENTTHREADED | COINIT_DISABLE_OLE1DDE);
    return SUCCEEDED(co);
}

static void task_panic(const char *what, HRESULT hr) {
    char buf[256];
    DWORD n = FormatMessageA(FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS, NULL, (DWORD) hr,
                             0, buf, sizeof(buf), NULL);
    while (n > 0 && (buf[n - 1] == '\r' || buf[n - 1] == '\n' || buf[n - 1] == '.')) buf[--n] = 0;
    if (n) janet_panicf("%s: %s (0x%08x)", what, buf, (unsigned) hr);
    janet_panicf("%s: 0x%08x", what, (unsigned) hr);
}

/* The Task Scheduler's root folder, connected as this user; NULL with HR
 * set when the service cannot be reached. */
static ITaskFolder *task_root(HRESULT *hr) {
    ITaskService *svc = NULL;
    ITaskFolder *root = NULL;
    *hr = CoCreateInstance(&CLSID_TaskScheduler, NULL, CLSCTX_INPROC_SERVER, &IID_ITaskService, (void **) &svc);
    if (FAILED(*hr)) return NULL;
    VARIANT empty;
    VariantInit(&empty);
    *hr = ITaskService_Connect(svc, empty, empty, empty, empty);
    if (SUCCEEDED(*hr)) {
        BSTR slash = SysAllocString(L"\\");
        *hr = ITaskService_GetFolder(svc, slash, &root);
        SysFreeString(slash);
    }
    ITaskService_Release(svc);
    return SUCCEEDED(*hr) ? root : NULL;
}

/* NAME's registered task, NULL when there is none (HR says why). */
static IRegisteredTask *task_named(ITaskFolder *root, const char *name, HRESULT *hr) {
    IRegisteredTask *task = NULL;
    wchar_t *w = wide(name);
    BSTR b = SysAllocString(w);
    janet_sfree(w);
    *hr = ITaskFolder_GetTask(root, b, &task);
    SysFreeString(b);
    return SUCCEEDED(*hr) ? task : NULL;
}

#define TASK_MISSING(hr) ((hr) == HRESULT_FROM_WIN32(ERROR_FILE_NOT_FOUND) || \
                          (hr) == HRESULT_FROM_WIN32(ERROR_PATH_NOT_FOUND))

/* (task-register name xml) -> true once the task NAME holds the definition
 * XML (created, or replaced), registered for this user's interactive
 * logon; raises with Windows' words when the scheduler refuses it. */
static Janet cfun_task_register(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    const char *name = (const char *) janet_getstring(argv, 0);
    const char *xml = (const char *) janet_getstring(argv, 1);
    int com = task_com_up();
    HRESULT hr;
    ITaskFolder *root = task_root(&hr);
    if (!root) { if (com) CoUninitialize(); task_panic("the Task Scheduler", hr); }
    wchar_t *wn = wide(name), *wx = wide(xml);
    BSTR bn = SysAllocString(wn), bx = SysAllocString(wx);
    janet_sfree(wn);
    janet_sfree(wx);
    VARIANT empty, sddl;
    VariantInit(&empty);
    VariantInit(&sddl);
    IRegisteredTask *task = NULL;
    hr = ITaskFolder_RegisterTask(root, bn, bx, TASK_CREATE_OR_UPDATE, empty, empty,
                                  TASK_LOGON_INTERACTIVE_TOKEN, sddl, &task);
    SysFreeString(bn);
    SysFreeString(bx);
    if (task) IRegisteredTask_Release(task);
    ITaskFolder_Release(root);
    if (com) CoUninitialize();
    if (FAILED(hr)) task_panic("registering the gateway's task", hr);
    return janet_wrap_true();
}

/* (task-delete name) -> true once the task NAME is gone, nil when there
 * was none. */
static Janet cfun_task_delete(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    const char *name = (const char *) janet_getstring(argv, 0);
    int com = task_com_up();
    HRESULT hr;
    ITaskFolder *root = task_root(&hr);
    if (!root) { if (com) CoUninitialize(); task_panic("the Task Scheduler", hr); }
    wchar_t *w = wide(name);
    BSTR b = SysAllocString(w);
    janet_sfree(w);
    hr = ITaskFolder_DeleteTask(root, b, 0);
    SysFreeString(b);
    ITaskFolder_Release(root);
    if (com) CoUninitialize();
    if (TASK_MISSING(hr)) return janet_wrap_nil();
    if (FAILED(hr)) task_panic("deleting the gateway's task", hr);
    return janet_wrap_true();
}

/* (task-state name) -> nil when no task NAME is registered, else
 * {:enabled :state :last-result :pids}: :state :running, :ready, :queued,
 * :disabled or :unknown; :last-result the exit code or HRESULT of its last
 * run (0x41303: never run); :pids the processes its running instances
 * started.  Raises when the scheduler cannot be reached. */
static Janet cfun_task_state(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    const char *name = (const char *) janet_getstring(argv, 0);
    int com = task_com_up();
    HRESULT hr;
    ITaskFolder *root = task_root(&hr);
    if (!root) { if (com) CoUninitialize(); task_panic("the Task Scheduler", hr); }
    IRegisteredTask *task = task_named(root, name, &hr);
    ITaskFolder_Release(root);
    if (!task) {
        if (com) CoUninitialize();
        if (TASK_MISSING(hr)) return janet_wrap_nil();
        task_panic("reading the gateway's task", hr);
    }
    TASK_STATE st = TASK_STATE_UNKNOWN;
    VARIANT_BOOL enabled = VARIANT_FALSE;
    LONG last = 0;
    IRegisteredTask_get_State(task, &st);
    IRegisteredTask_get_Enabled(task, &enabled);
    IRegisteredTask_get_LastTaskResult(task, &last);
    JanetArray *pids = janet_array(0);
    IRunningTaskCollection *running = NULL;
    if (SUCCEEDED(IRegisteredTask_GetInstances(task, 0, &running)) && running) {
        LONG count = 0;
        IRunningTaskCollection_get_Count(running, &count);
        for (LONG i = 1; i <= count; i++) {
            VARIANT at;
            VariantInit(&at);
            at.vt = VT_I4;
            at.lVal = i;
            IRunningTask *one = NULL;
            if (SUCCEEDED(IRunningTaskCollection_get_Item(running, at, &one)) && one) {
                DWORD pid = 0;
                if (SUCCEEDED(IRunningTask_get_EnginePID(one, &pid)) && pid)
                    janet_array_push(pids, janet_wrap_number((double) pid));
                IRunningTask_Release(one);
            }
        }
        IRunningTaskCollection_Release(running);
    }
    IRegisteredTask_Release(task);
    if (com) CoUninitialize();
    const char *word = st == TASK_STATE_RUNNING ? "running" : st == TASK_STATE_READY ? "ready"
                     : st == TASK_STATE_QUEUED ? "queued" : st == TASK_STATE_DISABLED ? "disabled" : "unknown";
    JanetKV *s = janet_struct_begin(4);
    janet_struct_put(s, janet_ckeywordv("enabled"), janet_wrap_boolean(enabled != VARIANT_FALSE));
    janet_struct_put(s, janet_ckeywordv("state"), janet_ckeywordv(word));
    janet_struct_put(s, janet_ckeywordv("last-result"), janet_wrap_number((double) (uint32_t) last));
    janet_struct_put(s, janet_ckeywordv("pids"), janet_wrap_array(pids));
    return janet_wrap_struct(janet_struct_end(s));
}

/* (task-control name verb) -> what VERB did to the task NAME: :run starts
 * it now (IRegisteredTask::Run), :stop ends its running instances
 * (IRegisteredTask::Stop), :enable and :disable set whether its logon
 * trigger fires.  nil when there is no such task. */
static Janet cfun_task_control(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    const char *name = (const char *) janet_getstring(argv, 0);
    JanetKeyword verb = janet_getkeyword(argv, 1);
    int com = task_com_up();
    HRESULT hr;
    ITaskFolder *root = task_root(&hr);
    if (!root) { if (com) CoUninitialize(); task_panic("the Task Scheduler", hr); }
    IRegisteredTask *task = task_named(root, name, &hr);
    ITaskFolder_Release(root);
    if (!task) {
        if (com) CoUninitialize();
        if (TASK_MISSING(hr)) return janet_wrap_nil();
        task_panic("reading the gateway's task", hr);
    }
    const char *what;
    if (!janet_cstrcmp(verb, "run")) {
        VARIANT none;
        VariantInit(&none);
        IRunningTask *one = NULL;
        hr = IRegisteredTask_Run(task, none, &one);
        if (one) IRunningTask_Release(one);
        what = "starting the gateway's task";
    } else if (!janet_cstrcmp(verb, "stop")) {
        hr = IRegisteredTask_Stop(task, 0);
        what = "stopping the gateway's task";
    } else if (!janet_cstrcmp(verb, "enable") || !janet_cstrcmp(verb, "disable")) {
        hr = IRegisteredTask_put_Enabled(task, janet_cstrcmp(verb, "enable") ? VARIANT_FALSE : VARIANT_TRUE);
        what = "enabling the gateway's task";
    } else {
        IRegisteredTask_Release(task);
        if (com) CoUninitialize();
        janet_panicf("expected :run, :stop, :enable or :disable, got %v", argv[1]);
    }
    IRegisteredTask_Release(task);
    if (com) CoUninitialize();
    if (FAILED(hr)) task_panic(what, hr);
    return janet_wrap_true();
}

/* ---- the stop event ---- */

/* (stop-event-open name) -> the named event NAME (Local\...), made when
 * none is, not signalled; a pointer only this process's stop-event-wait
 * reads. */
static Janet cfun_stop_event_open(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    wchar_t *w = wide((const char *) janet_getstring(argv, 0));
    HANDLE h = CreateEventW(NULL, TRUE, FALSE, w);
    janet_sfree(w);
    if (!h) win_panic("the gateway's stop event");
    /* An event left signalled by a stop that found nobody is no stop for
     * the organism opening it now. */
    ResetEvent(h);
    return janet_wrap_pointer(h);
}

/* (stop-event-wait event ms) -> true once EVENT is signalled (within MS
 * milliseconds, 0 to only look), false otherwise. */
static Janet cfun_stop_event_wait(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    HANDLE h = (HANDLE) janet_getpointer(argv, 0);
    int32_t ms = janet_getinteger(argv, 1);
    return janet_wrap_boolean(WaitForSingleObject(h, ms < 0 ? 0 : (DWORD) ms) == WAIT_OBJECT_0);
}

/* (stop-event-close event) */
static Janet cfun_stop_event_close(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    CloseHandle((HANDLE) janet_getpointer(argv, 0));
    return janet_wrap_nil();
}

/* (stop-event-set name) -> true when an organism holds the event NAME
 * open and it is now signalled; nil when none does. */
static Janet cfun_stop_event_set(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    wchar_t *w = wide((const char *) janet_getstring(argv, 0));
    HANDLE h = OpenEventW(EVENT_MODIFY_STATE, FALSE, w);
    janet_sfree(w);
    if (!h) return janet_wrap_nil();
    BOOL ok = SetEvent(h);
    CloseHandle(h);
    return janet_wrap_boolean(ok);
}

/* (console-detach log) -> true once this process, alone on a console of
 * its own (the one Windows gives a task's console program), has let go of
 * it and writes its standard output and error to the file LOG (appended);
 * false when it shares its console with others (a terminal's) or has none,
 * and keeps its streams. */
static Janet cfun_console_detach(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    const char *log = (const char *) janet_getstring(argv, 0);
    DWORD list[4];
    DWORD n = GetConsoleProcessList(list, 4);
    if (n != 1) return janet_wrap_false();
    wchar_t *w = wide(log);
    fflush(stdout);
    fflush(stderr);
    FILE *o = _wfreopen(w, L"ab", stdout);
    FILE *e = _wfreopen(w, L"ab", stderr);
    janet_sfree(w);
    if (!o || !e) return janet_wrap_false();
    setvbuf(stdout, NULL, _IONBF, 0);
    setvbuf(stderr, NULL, _IONBF, 0);
    SetStdHandle(STD_OUTPUT_HANDLE, (HANDLE) _get_osfhandle(_fileno(stdout)));
    SetStdHandle(STD_ERROR_HANDLE, (HANDLE) _get_osfhandle(_fileno(stderr)));
    FreeConsole();
    return janet_wrap_true();
}

/* (console-free) -> whether this process let go of the console it had:
 * what it starts after (start-successor) runs with none, on the standard
 * handles alone -- as from a service, or a GUI with no console. */
static Janet cfun_console_free(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    return janet_wrap_boolean(FreeConsole());
}

/* (process-parents) -> {pid parent-pid ...} for every process this user
 * can see (a Toolhelp snapshot): what ps -o pid,ppid prints on POSIX. */
static Janet cfun_process_parents(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    HANDLE snap = CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
    if (snap == INVALID_HANDLE_VALUE) win_panic("the process table");
    JanetTable *t = janet_table(64);
    PROCESSENTRY32W e;
    e.dwSize = sizeof(e);
    for (BOOL ok = Process32FirstW(snap, &e); ok; ok = Process32NextW(snap, &e))
        janet_table_put(t, janet_wrap_number((double) e.th32ProcessID),
                        janet_wrap_number((double) e.th32ParentProcessID));
    CloseHandle(snap);
    return janet_wrap_struct(janet_table_to_struct(t));
}

#else /* POSIX */

WINDOWS_ONLY(cfun_process_parents)
WINDOWS_ONLY(cfun_task_register)
WINDOWS_ONLY(cfun_task_delete)
WINDOWS_ONLY(cfun_task_state)
WINDOWS_ONLY(cfun_task_control)
WINDOWS_ONLY(cfun_stop_event_open)
WINDOWS_ONLY(cfun_stop_event_wait)
WINDOWS_ONLY(cfun_stop_event_close)
WINDOWS_ONLY(cfun_stop_event_set)
WINDOWS_ONLY(cfun_console_detach)
WINDOWS_ONLY(cfun_console_free)

#endif
/* ---- end win-native-service ---- */
/* ---- posix-native-tty ---- */
/*
 * The terminal's attributes and size on POSIX, by termios(3) and
 * ioctl(TIOCGWINSZ) on the device itself, in place of the stty(1) the port
 * ran for each (raw mode, echo, the size, the watchdog's restore).  The
 * saved attributes are struct termios's own bytes, opaque to Janet.  On
 * Windows the console API stands in (the console block); each refuses there.
 */

#ifndef _WIN32
#include <termios.h>
#include <sys/ioctl.h>

static int tty_open(Janet *argv) {
    const char *path = (const char *) janet_getstring(argv, 0);
    return open(path, O_RDWR | O_NOCTTY | O_CLOEXEC);
}

/* (tty-attributes path) -> the terminal's attributes (struct termios's
 * bytes), nil when PATH is no terminal */
static Janet cfun_tty_attributes(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    int fd = tty_open(argv);
    if (fd < 0) return janet_wrap_nil();
    struct termios t;
    int ok = tcgetattr(fd, &t) == 0;
    close(fd);
    if (!ok) return janet_wrap_nil();
    return janet_stringv((const uint8_t *) &t, (int32_t) sizeof(t));
}

/* (tty-set-attributes path attributes) -> whether PATH took ATTRIBUTES,
 * bytes tty-attributes answered (tcsetattr, TCSADRAIN as stty sets) */
static Janet cfun_tty_set_attributes(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    JanetByteView b = janet_getbytes(argv, 1);
    if (b.len != (int32_t) sizeof(struct termios)) return janet_wrap_false();
    int fd = tty_open(argv);
    if (fd < 0) return janet_wrap_false();
    struct termios t;
    memcpy(&t, b.bytes, sizeof(t));
    int ok = tcsetattr(fd, TCSADRAIN, &t) == 0;
    close(fd);
    return janet_wrap_boolean(ok);
}

/* (tty-raw path) -> whether PATH went raw, as `stty -icanon -echo -echoe
 * -echok -echonl -isig -iexten -ignbrk -brkint -parmrk -istrip -inlcr
 * -igncr -icrnl -ixon -parenb cs8 min 1 time 0` set it: output processing
 * kept, so a newline still carries its return */
static Janet cfun_tty_raw(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    int fd = tty_open(argv);
    if (fd < 0) return janet_wrap_false();
    struct termios t;
    int ok = tcgetattr(fd, &t) == 0;
    if (ok) {
        t.c_lflag &= ~(tcflag_t)(ICANON | ECHO | ECHOE | ECHOK | ECHONL | ISIG | IEXTEN);
        t.c_iflag &= ~(tcflag_t)(IGNBRK | BRKINT | PARMRK | ISTRIP | INLCR | IGNCR | ICRNL | IXON);
        t.c_cflag &= ~(tcflag_t)(PARENB | CSIZE);
        t.c_cflag |= CS8;
        t.c_cc[VMIN] = 1;
        t.c_cc[VTIME] = 0;
        ok = tcsetattr(fd, TCSADRAIN, &t) == 0;
    }
    close(fd);
    return janet_wrap_boolean(ok);
}

/* (tty-echo path on) -> whether PATH took echo ON or off (`stty [-]echo`) */
static Janet cfun_tty_echo(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 2);
    int on = janet_truthy(argv[1]);
    int fd = tty_open(argv);
    if (fd < 0) return janet_wrap_false();
    struct termios t;
    int ok = tcgetattr(fd, &t) == 0;
    if (ok) {
        if (on) t.c_lflag |= ECHO; else t.c_lflag &= ~(tcflag_t) ECHO;
        ok = tcsetattr(fd, TCSADRAIN, &t) == 0;
    }
    close(fd);
    return janet_wrap_boolean(ok);
}

/* (tty-sane path) -> whether PATH took sane attributes, as `stty sane`
 * gives them: line editing, echo, signal keys, CR/NL translation, output
 * processing; the watchdog's restore when raw mode saved nothing */
static Janet cfun_tty_sane(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    int fd = tty_open(argv);
    if (fd < 0) return janet_wrap_false();
    struct termios t;
    int ok = tcgetattr(fd, &t) == 0;
    if (ok) {
        t.c_iflag |= BRKINT | ICRNL | IXON;
        t.c_iflag &= ~(tcflag_t)(IGNBRK | PARMRK | ISTRIP | INLCR | IGNCR);
        t.c_oflag |= OPOST | ONLCR;
        t.c_lflag |= ICANON | ECHO | ECHOE | ECHOK | ISIG | IEXTEN;
        t.c_lflag &= ~(tcflag_t) ECHONL;
        t.c_cflag &= ~(tcflag_t)(PARENB | CSIZE);
        t.c_cflag |= CS8 | CREAD;
        t.c_cc[VMIN] = 1;
        t.c_cc[VTIME] = 0;
        ok = tcsetattr(fd, TCSADRAIN, &t) == 0;
    }
    close(fd);
    return janet_wrap_boolean(ok);
}

/* (tty-size path) -> [columns rows] of the terminal at PATH (TIOCGWINSZ),
 * nil when it is no terminal or reports none */
static Janet cfun_tty_size(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    int fd = tty_open(argv);
    if (fd < 0) return janet_wrap_nil();
    struct winsize w;
    int ok = ioctl(fd, TIOCGWINSZ, &w) == 0;
    close(fd);
    if (!ok || w.ws_col == 0 || w.ws_row == 0) return janet_wrap_nil();
    Janet pair[2] = {janet_wrap_number(w.ws_col), janet_wrap_number(w.ws_row)};
    return janet_wrap_tuple(janet_tuple_n(pair, 2));
}

/* (tty-resizes) -> how many times this process's terminal was given a size
 * (SIGWINCH) since the first call, which starts the count: a window made
 * smaller and back between two looks at its size shows in no size read. */
static volatile sig_atomic_t tty_resizes;
static void count_tty_resize(int sig) { (void) sig; tty_resizes++; }

static Janet cfun_tty_resizes(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 0);
    static int counting;
    if (!counting) {
        struct sigaction action;
        memset(&action, 0, sizeof action);
        action.sa_handler = count_tty_resize;
        action.sa_flags = SA_RESTART;
        sigemptyset(&action.sa_mask);
        counting = sigaction(SIGWINCH, &action, NULL) == 0;
    }
    return janet_wrap_integer((int32_t) tty_resizes);
}

/* The terminal read by select(2), for macOS and the BSDs: their kqueue
 * reports no terminal device readable, so the event loop never wakes for
 * one (libuv waits on a terminal there with select for the same reason).
 * (tty-poll-open path) -> a descriptor of its own on the terminal at PATH;
 * (tty-poll-read fd n ms) -> up to N bytes once some wait, waiting at most
 * MS milliseconds: a string, :timeout, or nil at the end;
 * (tty-poll-close fd). */
#include <sys/select.h>

static Janet cfun_tty_poll_open(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    const char *path = (const char *) janet_getstring(argv, 0);
    int fd = open(path, O_RDWR | O_NOCTTY | O_CLOEXEC | O_NONBLOCK);
    if (fd < 0) janet_panicf("could not open %s: %s", path, strerror(errno));
    if (fd >= FD_SETSIZE) {
        close(fd);
        janet_panicf("could not wait on %s: descriptor %d is past select's %d", path, fd, FD_SETSIZE);
    }
    return janet_wrap_integer(fd);
}

static Janet cfun_tty_poll_read(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 3);
    int fd = janet_getinteger(argv, 0);
    int32_t n = janet_getinteger(argv, 1);
    int32_t ms = janet_getinteger(argv, 2);
    if (fd < 0 || fd >= FD_SETSIZE) janet_panic("tty-poll-read: no such descriptor");
    if (n <= 0) n = 4096;
    if (ms < 0) ms = 0;
    fd_set set;
    FD_ZERO(&set);
    FD_SET(fd, &set);
    struct timeval tv = {ms / 1000, (ms % 1000) * 1000};
    int r = select(fd + 1, &set, NULL, NULL, &tv);
    if (r == 0 || (r < 0 && errno == EINTR)) return janet_ckeywordv("timeout");
    if (r < 0) return janet_wrap_nil();
    uint8_t *buf = janet_smalloc((size_t) n);
    ssize_t got = read(fd, buf, (size_t) n);
    Janet out;
    if (got > 0) out = janet_stringv(buf, (int32_t) got);
    else if (got < 0 && (errno == EAGAIN || errno == EINTR)) out = janet_ckeywordv("timeout");
    else out = janet_wrap_nil();
    janet_sfree(buf);
    return out;
}

/* (tty-poll-write fd bytes ms) -> how many of BYTES went, once the terminal
 * takes some (waiting at most MS milliseconds): 0 when it took none in
 * time, nil when it is gone.  A pseudo-terminal's buffer is small, and
 * kqueue reports no terminal writable either. */
static Janet cfun_tty_poll_write(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 3);
    int fd = janet_getinteger(argv, 0);
    JanetByteView bytes = janet_getbytes(argv, 1);
    int32_t ms = janet_getinteger(argv, 2);
    if (fd < 0 || fd >= FD_SETSIZE) janet_panic("tty-poll-write: no such descriptor");
    if (bytes.len == 0) return janet_wrap_integer(0);
    if (ms < 0) ms = 0;
    ssize_t n = write(fd, bytes.bytes, (size_t) bytes.len);
    if (n >= 0) return janet_wrap_integer((int32_t) n);
    if (errno != EAGAIN && errno != EINTR) return janet_wrap_nil();
    fd_set set;
    FD_ZERO(&set);
    FD_SET(fd, &set);
    struct timeval tv = {ms / 1000, (ms % 1000) * 1000};
    int r = select(fd + 1, NULL, &set, NULL, &tv);
    if (r <= 0) return (r < 0 && errno != EINTR) ? janet_wrap_nil() : janet_wrap_integer(0);
    n = write(fd, bytes.bytes, (size_t) bytes.len);
    if (n >= 0) return janet_wrap_integer((int32_t) n);
    return (errno == EAGAIN || errno == EINTR) ? janet_wrap_integer(0) : janet_wrap_nil();
}

static Janet cfun_tty_poll_close(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    close(janet_getinteger(argv, 0));
    return janet_wrap_nil();
}

#else

#define POSIX_TTY_ONLY(name) \
    static Janet name(int32_t argc, Janet *argv) { \
        (void) argc; (void) argv; \
        janet_panic("ncsys: a POSIX terminal call, and this is Windows (the console block stands in)"); \
    }
POSIX_TTY_ONLY(cfun_tty_attributes)
POSIX_TTY_ONLY(cfun_tty_set_attributes)
POSIX_TTY_ONLY(cfun_tty_raw)
POSIX_TTY_ONLY(cfun_tty_echo)
POSIX_TTY_ONLY(cfun_tty_sane)
POSIX_TTY_ONLY(cfun_tty_size)
POSIX_TTY_ONLY(cfun_tty_resizes)
POSIX_TTY_ONLY(cfun_tty_poll_open)
POSIX_TTY_ONLY(cfun_tty_poll_read)
POSIX_TTY_ONLY(cfun_tty_poll_close)
POSIX_TTY_ONLY(cfun_tty_poll_write)

#endif
/* ---- end posix-native-tty ---- */

/* ---- macos-memory-cap ---- */
/*
 * The eval worker's memory bound on macOS, which enforces neither
 * RLIMIT_AS (`ulimit -v', Linux's bound) nor RLIMIT_DATA: a thread of the
 * worker's own reads its footprint (task_info's phys_footprint, what
 * Activity Monitor shows as Memory) every 5 ms and ends the process past
 * the cap.  Windows' bound is the job object (job-confine).
 */
#ifdef __APPLE__
#include <mach/mach.h>
#include <pthread.h>

static uint64_t memory_cap_bytes = 0;

static uint64_t memory_footprint(void) {
    task_vm_info_data_t info;
    mach_msg_type_number_t n = TASK_VM_INFO_COUNT;
    if (task_info(mach_task_self(), TASK_VM_INFO, (task_info_t) &info, &n) != KERN_SUCCESS) return 0;
    return info.phys_footprint;
}

static void *memory_cap_watch(void *arg) {
    (void) arg;
    for (;;) {
        if (memory_footprint() > memory_cap_bytes) {
            static const char said[] = "nodecode worker: past its memory limit, ended\n";
            ssize_t w = write(2, said, sizeof(said) - 1);
            (void) w;
            _exit(137);
        }
        usleep(5000);
    }
    return NULL;
}

/* (memory-cap mb) -> true once a watcher holds this process to MB
 * megabytes; false when MB is not positive or a cap is already set. */
static Janet cfun_memory_cap(int32_t argc, Janet *argv) {
    janet_fixarity(argc, 1);
    double mb = janet_getnumber(argv, 0);
    if (mb <= 0 || memory_cap_bytes) return janet_wrap_false();
    memory_cap_bytes = (uint64_t) (mb * 1024.0 * 1024.0);
    pthread_t t;
    if (pthread_create(&t, NULL, memory_cap_watch, NULL) != 0) {
        memory_cap_bytes = 0;
        return janet_wrap_false();
    }
    pthread_detach(t);
    return janet_wrap_true();
}
#else
static Janet cfun_memory_cap(int32_t argc, Janet *argv) {
    (void) argv;
    janet_fixarity(argc, 1);
    return janet_wrap_nil();
}
#endif
/* ---- end macos-memory-cap ---- */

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
    /* ---- win-native-desktop ---- */
    {"dib-pixels", cfun_dib_pixels, "(dib-pixels bytes)\n\nA device-independent bitmap (CF_DIB or CF_DIBV5: its header, masks, palette and rows; 1, 4, 8, 16, 24 or 32 bits a pixel, BI_RGB or bit fields, bottom-up or top-down) as pixels {:width :height :channels :data}: RGB, or RGBA when its alpha shows something. Every platform."},
    {"clipboard-image", cfun_clipboard_image, "(clipboard-image)\n\nWindows: the clipboard's picture as it holds it -- [:png bytes] (the registered PNG format), [:files paths] (an Explorer copy), [:dib bytes] (CF_DIBV5, else CF_DIB) -- or nil."},
    {"clipboard-text", cfun_clipboard_text, "(clipboard-text)\n\nWindows: the clipboard's CF_UNICODETEXT as UTF-8, or nil."},
    {"clipboard-set-text", cfun_clipboard_set_text, "(clipboard-set-text text)\n\nWindows: put TEXT (UTF-8) on the clipboard as CF_UNICODETEXT; whether it took."},
    {"clipboard-put", cfun_clipboard_put, "(clipboard-put & format bytes)\n\nWindows: empty the clipboard and put each FORMAT's BYTES: :dib, :dibv5, :hdrop, :text (UTF-8, put as CF_UNICODETEXT) or a registered format's name; whether it took."},
    {"desktop-notice", cfun_desktop_notice, "(desktop-notice title body &opt seconds)\n\nWindows: a notification-area balloon (a toast on Windows 10 and 11) of TITLE and BODY, removed once it times out or is dismissed, or after SECONDS (10); whether the shell took it."},
    /* ---- win-native-archive ---- */
    {"write-at", cfun_write_at, "(write-at path offset bytes)\n\nMake PATH its first OFFSET bytes followed by BYTES; a write that fails leaves those OFFSET bytes and raises the system's reason."},
    {"touch-folder", cfun_touch_folder, "(touch-folder path)\n\nWindows: PATH's last-write time made now, a folder's too (os/touch refuses one there)."},
    /* ---- win-native-proc ---- */
    {"pixels-png", cfun_pixels_png, "(pixels-png width height channels data)\n\nWindows: RGB (3) or RGBA (4) pixel rows as a PNG's bytes, by the Windows Imaging Component; nil when it could not."},
    {"modified", cfun_modified, "(modified path)\n\nPATH's modification time in seconds since the epoch, its fraction kept; nil when nothing is there."},
    {"pid-live?", cfun_pid_live, "(pid-live? pid)\n\nWhether process PID exists: OpenProcess and GetExitCodeProcess on Windows, kill(PID, 0) on POSIX."},
    {"pid-signal", cfun_pid_signal, "(pid-signal pid signal)\n\nPOSIX: kill(2) SIGNAL, a number, to PID; whether it was delivered."},
    {"pid-kill-tree", cfun_pid_kill_tree, "(pid-kill-tree pid)\n\nWindows: end PID and every process descended from it (a Toolhelp snapshot, TerminateProcess); how many ended."},
    {"shell-open", cfun_shell_open, "(shell-open target)\n\nWindows: hand TARGET, a URL or path, to the shell's open verb (ShellExecuteExW); whether it took it."},
    /* ---- win-watchdog ---- */
    {"console-wait", cfun_console_wait, "(console-wait ms)\n\nWindows: :ready once an input record waits on CONIN$, :timeout after MS milliseconds, nil without a console."},
    {"console-inject", cfun_console_inject, "(console-inject records)\n\nWindows: put raw 20-byte INPUT_RECORDs on CONIN$ as if typed; how many went, nil without a console."},
    {"exit-process", cfun_exit_process, "(exit-process code)\n\nWindows: end the process now with CODE (ExitProcess), no teardown, every thread with it."},
    /* ---- end win-watchdog ---- */
    /* ---- win-native-rest ---- */
    {"console-ctrl-arm", cfun_console_ctrl_arm, "(console-ctrl-arm &opt hold-ms)\n\nWindows: take the console's control events from here (Ctrl-C and Ctrl-Break no longer end the process; a closing console waits up to HOLD-MS, 4500, for console-ctrl-done); whether the handler is installed."},
    {"console-ctrl-disarm", cfun_console_ctrl_disarm, "(console-ctrl-disarm)\n\nWindows: the console's control events end the process again."},
    {"console-ctrl-take", cfun_console_ctrl_take, "(console-ctrl-take)\n\nWindows: the control events since the last take: an :interrupt for each Ctrl-C or Ctrl-Break, then :close, :logoff or :shutdown while the console ends."},
    {"console-ctrl-done", cfun_console_ctrl_done, "(console-ctrl-done)\n\nWindows: a closing console's wait is over."},
    {"console-read-line", cfun_console_read_line, "(console-read-line)\n\nWindows: a line typed at the console (ReadConsoleW, cooked) as UTF-8 without its ending; :interrupt when Ctrl-C cut it short; nil at the end of input or without a console. Blocks."},
    {"file-id", cfun_file_id, "(file-id path)\n\nThe identity of what PATH names, links followed: VOLUME:INDEX on Windows, DEV:INO on POSIX; nil when nothing is there."},
    {"symlink-create", cfun_symlink_create, "(symlink-create link target &opt folder)\n\nWindows: a symbolic link at LINK naming TARGET (a folder's with FOLDER), unprivileged where Developer Mode allows; true, or nil when Windows grants no link."},
    {"os-version", cfun_os_version, "(os-version)\n\nWindows: the running Windows' MAJOR.MINOR.BUILD (RtlGetVersion), or nil."},
    /* ---- end win-native-rest ---- */
    /* ---- win-native-sandbox ---- */
    {"job-confine", cfun_job_confine, "(job-confine memory-mb)\n\nWindows: put this process in a job object of its own: MEMORY-MB megabytes of committed memory at most (none when 0), no clipboard, desktops, display settings, global atoms, foreign USER handles, system parameters or logoff, its children held and ended with it."},
    {"acl-set", cfun_acl_set, "(acl-set path sid modes)\n\nWindows: replace PATH's explicit entries for SID (S-1-...) with MODES, a list of :read, :modify, :deny-read, :deny-write; inherited within a folder."},
    {"acl-sids", cfun_acl_sids, "(acl-sids path)\n\nWindows: PATH's DACL as [kind sid mask inherited] rows, kind :allow or :deny; nil when unreadable."},
    {"jail-run", cfun_jail_run, "(jail-run argv env jail-sid)\n\nWindows: run ARGV under this process's token restricted to JAIL-SID, Everyone, Users, RESTRICTED and the logon session (no privileges), ENV its whole environment, on this process's standard handles; its exit code."},
    /* ---- end win-native-sandbox ---- */
    /* ---- win-native-service ---- */
    {"task-register", cfun_task_register, "(task-register name xml)\n\nWindows: register the Task Scheduler task NAME (this user's, interactive logon) from its XML definition, created or replaced; true."},
    {"task-delete", cfun_task_delete, "(task-delete name)\n\nWindows: delete the task NAME; true, nil when there was none."},
    {"task-state", cfun_task_state, "(task-state name)\n\nWindows: the task NAME as {:enabled :state :last-result :pids}, nil when none is registered."},
    {"task-control", cfun_task_control, "(task-control name verb)\n\nWindows: :run, :stop, :enable or :disable the task NAME; true, nil when there is no such task."},
    {"stop-event-open", cfun_stop_event_open, "(stop-event-open name)\n\nWindows: the named event NAME, made when none is, reset."},
    {"stop-event-wait", cfun_stop_event_wait, "(stop-event-wait event ms)\n\nWindows: whether EVENT is signalled within MS milliseconds."},
    {"stop-event-close", cfun_stop_event_close, "(stop-event-close event)"},
    {"stop-event-set", cfun_stop_event_set, "(stop-event-set name)\n\nWindows: signal the named event NAME; true, nil when no process holds it."},
    {"console-free", cfun_console_free, "(console-free)\n\nWindows: let go of this process's console; whether there was one."},
    {"console-detach", cfun_console_detach, "(console-detach log)\n\nWindows: alone on a console of its own, let go of it and write stdout and stderr to LOG; whether it did."},
    {"process-parents", cfun_process_parents, "(process-parents)\n\nWindows: every process's parent, {pid parent-pid ...}, from a Toolhelp snapshot."},
    /* ---- end win-native-service ---- */
    /* ---- win-native-private ---- */
    {"owner-only", cfun_owner_only, "(owner-only path &opt folder)\n\nWindows: PATH's DACL made protected, one ACE: full control for this process's user (a FOLDER's inherited by what is made in it) -- what 0600 and 0700 are on POSIX; whether it took."},
    {"owner-only?", cfun_owner_only_p, "(owner-only? path)\n\nWindows: whether PATH's DACL is protected and every entry admits this process's user; nil when it cannot be read."},
    {"known-folder", cfun_known_folder, "(known-folder which)\n\nWindows: the path of :profile, :local-app-data or :roaming-app-data (SHGetKnownFolderPath), or nil."},
    {"temp-path", cfun_temp_path, "(temp-path)\n\nWindows: the user's temporary folder (GetTempPathW), or nil."},
    /* ---- end win-native-private ---- */
    /* ---- posix-native-tty ---- */
    {"tty-attributes", cfun_tty_attributes, "(tty-attributes path)\n\nPOSIX: the terminal's attributes at PATH (struct termios's bytes), nil when PATH is no terminal."},
    {"tty-set-attributes", cfun_tty_set_attributes, "(tty-set-attributes path attributes)\n\nPOSIX: set what tty-attributes answered; whether it took."},
    {"tty-raw", cfun_tty_raw, "(tty-raw path)\n\nPOSIX: raw mode on PATH, output processing kept; whether it took."},
    {"tty-echo", cfun_tty_echo, "(tty-echo path on)\n\nPOSIX: echo on or off; whether it took."},
    {"tty-sane", cfun_tty_sane, "(tty-sane path)\n\nPOSIX: stty sane's attributes on PATH; whether it took."},
    {"tty-size", cfun_tty_size, "(tty-size path)\n\nPOSIX: [columns rows] of the terminal at PATH (TIOCGWINSZ), nil when none."},
    {"tty-resizes", cfun_tty_resizes, "(tty-resizes)\n\nPOSIX: how many times this process's terminal was given a size (SIGWINCH) since the first call, which starts the count."},
    {"memory-cap", cfun_memory_cap, "(memory-cap mb)\n\nmacOS: end this process once its footprint passes MB megabytes (a watcher thread); true once set, false for no MB or a second cap, nil elsewhere."},
    {"tty-poll-open", cfun_tty_poll_open, "(tty-poll-open path)\n\nPOSIX: a descriptor of its own on the terminal at PATH, for tty-poll-read and tty-poll-write: macOS's and the BSDs' kqueue reports no terminal readable."},
    {"tty-poll-read", cfun_tty_poll_read, "(tty-poll-read fd n ms)\n\nPOSIX: up to N bytes from FD once some wait (select), waiting at most MS milliseconds: a string, :timeout, or nil at the end. Blocks the thread up to MS."},
    {"tty-poll-write", cfun_tty_poll_write, "(tty-poll-write fd bytes ms)\n\nPOSIX: write BYTES to the tty-poll-open descriptor FD, waiting at most MS milliseconds for room (select): how many went (0: none in time), nil when the terminal is gone."},
    {"tty-poll-close", cfun_tty_poll_close, "(tty-poll-close fd)\n\nPOSIX: let go of a tty-poll-open descriptor."},
    /* ---- end posix-native-tty ---- */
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
