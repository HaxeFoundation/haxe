#include <stdbool.h>

#include <caml/misc.h>
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <caml/alloc.h>

#include <openssl/evp.h>

CAMLnoret void ml_ssl_raise_error_string(const char *);

#define Key_val(v) *((EVP_PKEY **)Data_custom_val(v))

static const EVP_MD *get_md(int alg) {
    switch (alg) {
        case 0: return EVP_md5();
        case 1: return EVP_sha1();
        case 2: return EVP_sha224();
        case 3: return EVP_sha256();
        case 4: return EVP_sha384();
        case 5: return EVP_sha512();
        case 6: return EVP_ripemd160();
        default:
            ml_ssl_raise_error_string("Unsupported hash algorithm");
    }
}

CAMLprim value ml_digest_make(value data, value alg) {
    CAMLparam2(data, alg);
    CAMLlocal1(hash);

    const EVP_MD *md = get_md(Int_val(alg));

    hash = caml_alloc_string(EVP_MD_size(md));

    EVP_Digest(Bytes_val(data), caml_string_length(data), Bytes_val(hash), NULL, md, NULL);

    CAMLreturn(hash);
}

CAMLprim value ml_digest_sign(value data, value key, value alg) {
    CAMLparam3(data, key, alg);
    CAMLlocal1(signature);

    EVP_MD_CTX *ctx = EVP_MD_CTX_new();

    const EVP_MD *md = get_md(Int_val(alg));

    EVP_PKEY *pkey = Key_val(key);

    EVP_DigestSignInit(ctx, NULL, md, NULL, pkey);
    EVP_DigestSignUpdate(ctx, Bytes_val(data), caml_string_length(data));
    
    size_t siglen;
    EVP_DigestSignFinal(ctx, NULL, &siglen);
    signature = caml_alloc_string(siglen);
    
    EVP_DigestSignFinal(ctx, Bytes_val(signature), &siglen);
    EVP_MD_CTX_free(ctx);

    CAMLreturn(signature);
}

CAMLprim value ml_digest_verify(value data, value signature, value key, value alg) {
    CAMLparam4(data, signature, key, alg);

    EVP_MD_CTX *ctx = EVP_MD_CTX_new();

    const EVP_MD *md = get_md(Int_val(alg));

    EVP_PKEY *pkey = Key_val(key);

    EVP_DigestVerifyInit(ctx, NULL, md, NULL, pkey);
    EVP_DigestVerifyUpdate(ctx, Bytes_val(data), caml_string_length(data));
  
    int r = EVP_DigestVerifyFinal(ctx, Bytes_val(signature), caml_string_length(signature));

    bool success = r == 1;

    EVP_MD_CTX_free(ctx);

    CAMLreturn(Val_bool(success));
}