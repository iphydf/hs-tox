/*
 * Encrypt Web Push messages as RFC 8291 says, in one aes128gcm record (RFC
 * 8188).
 */

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#include <openssl/bn.h>
#include <openssl/core_names.h>
#include <openssl/crypto.h>
#include <openssl/evp.h>
#include <openssl/kdf.h>
#include <openssl/param_build.h>
#include <openssl/rand.h>

enum {
    KEY_SIZE = 65,
    PRIVATE_SIZE = 32,
    AUTH_SIZE = 16,
    SALT_SIZE = 16,
    RECORD_SIZE = 4096,
    HEADER_SIZE = SALT_SIZE + 4 + 1 + KEY_SIZE,
    TAG_SIZE = 16,
};

static int hkdf(const uint8_t *salt, size_t salt_length, const uint8_t *ikm, size_t ikm_length, const uint8_t *info,
                size_t info_length, uint8_t *out, size_t out_length)
{
    EVP_KDF *kdf = EVP_KDF_fetch(NULL, "HKDF", NULL);
    EVP_KDF_CTX *ctx = EVP_KDF_CTX_new(kdf);
    EVP_KDF_free(kdf);
    if (ctx == NULL) {
        return 0;
    }
    OSSL_PARAM params[] = {
        OSSL_PARAM_construct_utf8_string(OSSL_KDF_PARAM_DIGEST, (char *)"SHA256", 0),
        OSSL_PARAM_construct_octet_string(OSSL_KDF_PARAM_SALT, (void *)salt, salt_length),
        OSSL_PARAM_construct_octet_string(OSSL_KDF_PARAM_KEY, (void *)ikm, ikm_length),
        OSSL_PARAM_construct_octet_string(OSSL_KDF_PARAM_INFO, (void *)info, info_length),
        OSSL_PARAM_construct_end(),
    };
    const int ok = EVP_KDF_derive(ctx, out, out_length, params) == 1;
    EVP_KDF_CTX_free(ctx);
    return ok;
}

/* Make a P-256 key from an uncompressed public point. The private scalar is
 * optional. */
static EVP_PKEY *p256(const uint8_t *private_key, const uint8_t public_key[KEY_SIZE])
{
    EVP_PKEY *key = NULL;
    BIGNUM *scalar = private_key != NULL ? BN_bin2bn(private_key, PRIVATE_SIZE, NULL) : NULL;
    OSSL_PARAM_BLD *build = OSSL_PARAM_BLD_new();
    OSSL_PARAM *params = NULL;
    EVP_PKEY_CTX *ctx = EVP_PKEY_CTX_new_from_name(NULL, "EC", NULL);
    if (build != NULL && ctx != NULL && (private_key == NULL || scalar != NULL)
        && OSSL_PARAM_BLD_push_utf8_string(build, OSSL_PKEY_PARAM_GROUP_NAME, "P-256", 0)
        && OSSL_PARAM_BLD_push_octet_string(build, OSSL_PKEY_PARAM_PUB_KEY, public_key, KEY_SIZE)
        && (scalar == NULL || OSSL_PARAM_BLD_push_BN(build, OSSL_PKEY_PARAM_PRIV_KEY, scalar))
        && (params = OSSL_PARAM_BLD_to_param(build)) != NULL && EVP_PKEY_fromdata_init(ctx) == 1) {
        EVP_PKEY_fromdata(ctx, &key, scalar != NULL ? EVP_PKEY_KEYPAIR : EVP_PKEY_PUBLIC_KEY, params);
    }
    EVP_PKEY_CTX_free(ctx);
    OSSL_PARAM_free(params);
    OSSL_PARAM_BLD_free(build);
    BN_clear_free(scalar);
    return key;
}

/* Derive the content key and nonce from the ECDH secret of the two keys, the
 * auth secret, both public keys and the salt. */
static int keys(EVP_PKEY *ours, EVP_PKEY *theirs, const uint8_t ua_public[KEY_SIZE],
                const uint8_t as_public[KEY_SIZE], const uint8_t auth[AUTH_SIZE], const uint8_t salt[SALT_SIZE],
                uint8_t cek[16], uint8_t nonce[12])
{
    static const char key_label[] = "WebPush: info";
    static const char cek_label[] = "Content-Encoding: aes128gcm";
    static const char nonce_label[] = "Content-Encoding: nonce";
    uint8_t secret[32], ikm[32];
    uint8_t key_info[sizeof key_label + 2 * KEY_SIZE];
    size_t secret_length = sizeof secret;
    int ok = 0;

    EVP_PKEY_CTX *derive = EVP_PKEY_CTX_new_from_pkey(NULL, ours, NULL);
    if (derive == NULL || EVP_PKEY_derive_init(derive) != 1 || EVP_PKEY_derive_set_peer(derive, theirs) != 1
        || EVP_PKEY_derive(derive, secret, &secret_length) != 1 || secret_length != sizeof secret) {
        goto done;
    }

    /* The info strings end in NUL bytes. */
    memcpy(key_info, key_label, sizeof key_label);
    memcpy(key_info + sizeof key_label, ua_public, KEY_SIZE);
    memcpy(key_info + sizeof key_label + KEY_SIZE, as_public, KEY_SIZE);
    ok = hkdf(auth, AUTH_SIZE, secret, sizeof secret, key_info, sizeof key_info, ikm, sizeof ikm)
         && hkdf(salt, SALT_SIZE, ikm, sizeof ikm, (const uint8_t *)cek_label, sizeof cek_label, cek, 16)
         && hkdf(salt, SALT_SIZE, ikm, sizeof ikm, (const uint8_t *)nonce_label, sizeof nonce_label, nonce, 12);

done:
    OPENSSL_cleanse(secret, sizeof secret);
    OPENSSL_cleanse(ikm, sizeof ikm);
    EVP_PKEY_CTX_free(derive);
    return ok;
}

static int seal_with(EVP_PKEY *ours, const uint8_t as_public[KEY_SIZE], const uint8_t salt[SALT_SIZE],
                     const uint8_t ua_public[KEY_SIZE], const uint8_t auth[AUTH_SIZE], const uint8_t *record,
                     size_t record_length, uint8_t *body)
{
    uint8_t cek[16], nonce[12];
    int ok = 0, length = 0;
    EVP_PKEY *theirs = p256(NULL, ua_public);
    EVP_CIPHER_CTX *cipher = EVP_CIPHER_CTX_new();
    if (theirs == NULL || cipher == NULL || !keys(ours, theirs, ua_public, as_public, auth, salt, cek, nonce)) {
        goto done;
    }

    memcpy(body, salt, SALT_SIZE);
    body[SALT_SIZE] = (uint8_t)(RECORD_SIZE >> 24);
    body[SALT_SIZE + 1] = (uint8_t)(RECORD_SIZE >> 16);
    body[SALT_SIZE + 2] = (uint8_t)(RECORD_SIZE >> 8);
    body[SALT_SIZE + 3] = (uint8_t)RECORD_SIZE;
    body[SALT_SIZE + 4] = KEY_SIZE;
    memcpy(body + SALT_SIZE + 5, as_public, KEY_SIZE);

    uint8_t *out = body + HEADER_SIZE;
    ok = EVP_EncryptInit_ex(cipher, EVP_aes_128_gcm(), NULL, cek, nonce) == 1
         && EVP_EncryptUpdate(cipher, out, &length, record, (int)record_length) == 1
         && EVP_EncryptFinal_ex(cipher, out + length, &length) == 1
         && EVP_CIPHER_CTX_ctrl(cipher, EVP_CTRL_GCM_GET_TAG, TAG_SIZE, out + record_length) == 1;

done:
    OPENSSL_cleanse(cek, sizeof cek);
    EVP_CIPHER_CTX_free(cipher);
    EVP_PKEY_free(theirs);
    return ok;
}

/* Encrypt a record (a message and its delimiter) with our key pair and salt.
 * The body needs HEADER_SIZE + record_length + TAG_SIZE bytes. Returns 1 on
 * success. */
int htox_web_push_seal(const uint8_t as_private[PRIVATE_SIZE], const uint8_t as_public[KEY_SIZE],
                       const uint8_t salt[SALT_SIZE], const uint8_t ua_public[KEY_SIZE], const uint8_t auth[AUTH_SIZE],
                       const uint8_t *record, size_t record_length, uint8_t *body)
{
    EVP_PKEY *ours = p256(as_private, as_public);
    const int ok = ours != NULL && seal_with(ours, as_public, salt, ua_public, auth, record, record_length, body);
    EVP_PKEY_free(ours);
    return ok;
}

/* Encrypt a record with a new key pair and salt. The body needs HEADER_SIZE +
 * record_length + TAG_SIZE bytes. Returns 1 on success. */
int htox_web_push_encrypt(const uint8_t ua_public[KEY_SIZE], const uint8_t auth[AUTH_SIZE], const uint8_t *record,
                          size_t record_length, uint8_t *body)
{
    uint8_t salt[SALT_SIZE], as_public[KEY_SIZE];
    size_t public_length = 0;
    EVP_PKEY *ours = EVP_PKEY_Q_keygen(NULL, NULL, "EC", "P-256");
    const int ok = ours != NULL && RAND_bytes(salt, sizeof salt) == 1
                   && EVP_PKEY_get_octet_string_param(ours, OSSL_PKEY_PARAM_PUB_KEY, as_public, sizeof as_public,
                                                      &public_length) == 1
                   && public_length == KEY_SIZE
                   && seal_with(ours, as_public, salt, ua_public, auth, record, record_length, body);
    EVP_PKEY_free(ours);
    return ok;
}

/* Make the device's P-256 key pair and auth secret. Returns 1 on success. */
int htox_web_push_keys(uint8_t ua_private[PRIVATE_SIZE], uint8_t ua_public[KEY_SIZE], uint8_t auth[AUTH_SIZE])
{
    BIGNUM *scalar = NULL;
    size_t public_length = 0;
    EVP_PKEY *key = EVP_PKEY_Q_keygen(NULL, NULL, "EC", "P-256");
    const int ok = key != NULL && EVP_PKEY_get_bn_param(key, OSSL_PKEY_PARAM_PRIV_KEY, &scalar) == 1
                   && BN_bn2binpad(scalar, ua_private, PRIVATE_SIZE) == PRIVATE_SIZE
                   && EVP_PKEY_get_octet_string_param(key, OSSL_PKEY_PARAM_PUB_KEY, ua_public, KEY_SIZE,
                                                      &public_length) == 1
                   && public_length == KEY_SIZE && RAND_bytes(auth, AUTH_SIZE) == 1;
    BN_clear_free(scalar);
    EVP_PKEY_free(key);
    return ok;
}

/* Decrypt a push body into record, which has room for body_length bytes.
 * Returns the record length without the tag. Returns -1 if the body isn't one
 * record for these keys. */
int htox_web_push_open(const uint8_t ua_private[PRIVATE_SIZE], const uint8_t ua_public[KEY_SIZE],
                       const uint8_t auth[AUTH_SIZE], const uint8_t *body, size_t body_length, uint8_t *record)
{
    uint8_t cek[16], nonce[12];
    int length = 0, more = 0, opened = -1;
    if (body_length < HEADER_SIZE + TAG_SIZE || body[SALT_SIZE + 4] != KEY_SIZE || body_length > RECORD_SIZE) {
        return -1;
    }
    const uint8_t *salt = body;
    const uint8_t *as_public = body + SALT_SIZE + 5;
    const uint8_t *in = body + HEADER_SIZE;
    const size_t in_length = body_length - HEADER_SIZE - TAG_SIZE;

    EVP_PKEY *ours = p256(ua_private, ua_public);
    EVP_PKEY *theirs = p256(NULL, as_public);
    EVP_CIPHER_CTX *cipher = EVP_CIPHER_CTX_new();
    if (ours != NULL && theirs != NULL && cipher != NULL
        && keys(ours, theirs, ua_public, as_public, auth, salt, cek, nonce)
        && EVP_DecryptInit_ex(cipher, EVP_aes_128_gcm(), NULL, cek, nonce) == 1
        && EVP_DecryptUpdate(cipher, record, &length, in, (int)in_length) == 1
        && EVP_CIPHER_CTX_ctrl(cipher, EVP_CTRL_GCM_SET_TAG, TAG_SIZE, (void *)(in + in_length)) == 1
        && EVP_DecryptFinal_ex(cipher, record + length, &more) == 1) {
        opened = length + more;
    }
    OPENSSL_cleanse(cek, sizeof cek);
    EVP_CIPHER_CTX_free(cipher);
    EVP_PKEY_free(theirs);
    EVP_PKEY_free(ours);
    return opened;
}
