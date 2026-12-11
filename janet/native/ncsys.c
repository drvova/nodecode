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
    {"try-lock", cfun_try_lock, "(try-lock path)\n\nTake an exclusive OS lock on path, or nil when another process holds it."},
    {"unlock", cfun_unlock, "(unlock lock)"},
    {"lock-held?", cfun_lock_held, "(lock-held? path)\n\nWhether another process holds the lock on path."},
    {NULL, NULL, NULL}
};

JANET_MODULE_ENTRY(JanetTable *env) {
    janet_cfuns(env, "ncsys", cfuns);
}
