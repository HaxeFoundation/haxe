#include <caml/misc.h>
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/custom.h>
#include <caml/fail.h>

#include <openssl/evp.h>
#include <openssl/pem.h>
#include <openssl/ui.h>
#include <openssl/err.h>

#include <stdbool.h>

CAMLnoret void ml_ssl_raise_error_string(const char *);

#define Key_val(v) *((EVP_PKEY **)Data_custom_val(v))

static void ml_pkey_finalize(value v)
{
    EVP_PKEY *key = Key_val(v);
    if (key != NULL)
    {
        EVP_PKEY_free(key);
    }
}

static struct custom_operations pkey_ops = {
    .identifier = "ml_ssl_ctx",
    .finalize = ml_pkey_finalize,
    .compare = custom_compare_default,
    .hash = custom_hash_default,
    .serialize = custom_serialize_default,
    .deserialize = custom_deserialize_default,
};

CAMLprim value ml_key_load_file(value file, value is_public, value vpass)
{
    CAMLparam3(file, is_public, vpass);
    CAMLlocal1(vkey);

    bool is_public_ = Is_some(is_public) ? Bool_val(Field(is_public, 0)) : false;

    const char *pass = NULL;
    if (Is_some(vpass))
    {
        value pass_value = Field(vpass, 0);
        pass = String_val(pass_value);
    }

    BIO *bio = BIO_new_file(String_val(file), "r");

    EVP_PKEY *pkey = NULL;

    if (is_public_)
    {
        pkey = PEM_read_bio_PUBKEY(bio, NULL, NULL, (void *)pass);
        if (!pkey) {
            uint32_t error = ERR_peek_error();
            if (ERR_GET_LIB(error) == ERR_LIB_PEM &&
                ERR_GET_REASON(error) == PEM_R_NO_START_LINE)
            {
                ERR_clear_error();
            } else {
                ml_ssl_raise_error_string("invalid PEM data");
            }
        }
    }
    else
    {
        pkey = PEM_read_bio_PrivateKey(bio, NULL, NULL, (void *)pass);
        if (!pkey)
        {
            uint32_t error = ERR_peek_error();
            if (ERR_GET_LIB(error) == ERR_LIB_PEM &&
                ERR_GET_REASON(error) == PEM_R_NO_START_LINE)
            {
                ERR_clear_error();
            }
            else
            {
                ml_ssl_raise_error_string("invalid PEM data");
            }
        }
    }

    if (pkey) {
      vkey = caml_alloc_custom(&pkey_ops, sizeof(EVP_PKEY *), 0, 1);
      Key_val(vkey) = pkey;
      CAMLreturn(vkey);
    }

    int r = BIO_reset(bio);
    if (r < 0) {
        ml_ssl_raise_error_string("failed to reset BIO");
    }

    if (Bool_val(is_public))
    {
        pkey = d2i_PUBKEY_bio(bio, NULL);
    }
    else
    {
        pkey = d2i_PrivateKey_bio(bio, NULL);
    }

    if (pkey) {
        vkey = caml_alloc_custom(&pkey_ops, sizeof(EVP_PKEY *), 0, 1);
        Key_val(vkey) = pkey;
        CAMLreturn(vkey);
    }
 
    ml_ssl_raise_error_string("failed to read key from file");
}

CAMLprim value ml_key_read_pem(value data, value is_public, value vpass) {
    CAMLparam3(data, is_public, vpass);
    CAMLlocal1(vkey);

    BIO *mem = BIO_new_mem_buf(Bytes_val(data), caml_string_length(data));

    const char *pass = NULL;
    if (Is_some(vpass)) {
        pass = String_val(Field(vpass, 0));
    }
    EVP_PKEY *key;
    if (Bool_val(is_public)) {
        key = PEM_read_bio_PUBKEY(mem, NULL, NULL, (void*)pass);
    } else {
        key = PEM_read_bio_PrivateKey(mem, NULL, NULL, (void*)pass);
    }

    if (!key) {
        ml_ssl_raise_error_string("failed to read PEM");
    }

    vkey = caml_alloc_custom(&pkey_ops, sizeof(EVP_PKEY *), 0, 1);
    Key_val(vkey) = key;

    CAMLreturn(vkey);
}

CAMLprim value ml_key_read_der(value data, value is_public) {
    CAMLparam2(data, is_public);
    CAMLlocal1(vkey);

    EVP_PKEY *key;
    const unsigned char *buf = (void*)Bytes_val(data);
    if (Bool_val(is_public)) {
        key = d2i_PUBKEY(NULL, &buf, caml_string_length(data));
    } else {
        key = d2i_AutoPrivateKey(NULL, &buf, caml_string_length(data));
    }

    if (!key) {
        ml_ssl_raise_error_string("failed to read DER");
    }

    vkey = caml_alloc_custom(&pkey_ops, sizeof(EVP_PKEY *), 0, 1);
    Key_val(vkey) = key;

    CAMLreturn(vkey);
}