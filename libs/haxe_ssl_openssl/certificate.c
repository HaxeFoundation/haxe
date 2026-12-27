#include <caml/misc.h>
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/alloc.h>

#include <string.h>

#include <openssl/x509.h>
#include <openssl/x509v3.h>
#include <openssl/pem.h>
#include <openssl/err.h>

CAMLnoret void ml_ssl_raise_error_string(const char *);

#define Cert_val(v) *((X509**)Data_custom_val(v))

static void ml_cert_finalize(value v)
{
    X509 *key = Cert_val(v);
    if (key != NULL)
    {
        X509_free(key);
    }
}

static struct custom_operations cert_ops = {
    .identifier = "ml_cert",
    .finalize = ml_cert_finalize,
    .compare = custom_compare_default,
    .hash = custom_hash_default,
    .serialize = custom_serialize_default,
    .deserialize = custom_deserialize_default,
};

value ml_cert_to_value(X509 *cert) {
    CAMLparam0();
    CAMLlocal1(vcert);
    vcert = caml_alloc_custom(&cert_ops, sizeof(X509 *), 0, 1);
    Cert_val(vcert) = cert;
    CAMLreturn(vcert);
}

CAMLprim value ml_cert_from_bytes(value bytes) {
    CAMLparam1(bytes);

    const unsigned char *data = Bytes_val(bytes);
    X509 *cert = d2i_X509_AUX(NULL, &data, caml_string_length(bytes));
    if (!cert) {
        ml_ssl_raise_error_string("invalid DER");
    }

    CAMLreturn(ml_cert_to_value(cert));
}

static value certs_from_bio(BIO *bio) {
    CAMLparam0();
    CAMLlocal4(leaf, chain, vcert, tmp);

    leaf = chain = caml_alloc_small(2, Tag_cons);

    ERR_clear_error();

    X509 *cert = PEM_read_bio_X509_AUX(bio, NULL, NULL, NULL);

    if (!cert)
    {
        ml_ssl_raise_error_string("failed to read leaf certificate");
    }

    vcert = caml_alloc_custom(&cert_ops, sizeof(X509 *), 0, 1);
    Cert_val(vcert) = cert;
    Store_field(chain, 0, vcert);
    Store_field(chain, 1, Val_emptylist);

    while (1)
    {
        X509 *cert = PEM_read_bio_X509_AUX(bio, NULL, NULL, NULL);
        if (!cert)
        {
            break;
        }
        vcert = caml_alloc_custom(&cert_ops, sizeof(X509 *), 0, 1);
        Cert_val(vcert) = cert;
        tmp = caml_alloc_small(2, Tag_cons);
        Store_field(tmp, 0, vcert);
        Store_field(tmp, 1, Val_emptylist);

        Store_field(chain, 1, tmp);
        chain = tmp;
    }

    CAMLreturn(leaf);
}

CAMLprim value ml_cert_from_file(value file) {
    CAMLparam1(file);

    CAMLlocal1(tmp);
    const char *filename = String_val(file);

    BIO *bio = BIO_new_file(filename, "r");
    if (!bio) {
      ERR_print_errors_fp(stderr);
      ml_ssl_raise_error_string("failed to open BIO for file");
    }
    tmp = certs_from_bio(bio);
    BIO_free(bio);
    CAMLreturn(tmp);
}

CAMLprim value ml_cert_from_string(value s) {
    CAMLparam1(s);

    CAMLlocal1(tmp);

    ERR_clear_error();
    BIO *bio = BIO_new_mem_buf(Bytes_val(s), caml_string_length(s));
    if (!bio) {
        ERR_print_errors_fp(stderr);
        ml_ssl_raise_error_string("failed to create BIO from string");
    }
    tmp = certs_from_bio(bio);
    BIO_free(bio);
    CAMLreturn(tmp);
}

CAMLprim value ml_cert_get_subject(value crt, value vname) {
    CAMLparam2(crt, vname);
    CAMLlocal1(ret);

    X509 *cert = Cert_val(crt);
    const char *name = String_val(vname);
    int nid = OBJ_txt2nid(name);

    const X509_NAME *issuer = X509_get_subject_name(cert);
    int idx = X509_NAME_get_index_by_NID(issuer, nid, -1);
    if (idx < 0) {
        CAMLreturn(Val_none);
    }

    const X509_NAME_ENTRY *entry = X509_NAME_get_entry(issuer, idx);
    if (!entry) {
      CAMLreturn(Val_none);
    }
    const ASN1_STRING *s = X509_NAME_ENTRY_get_data(entry);
    if (!s) {
      CAMLreturn(Val_none);
    }
    unsigned char *buf = NULL;
    int length = ASN1_STRING_to_UTF8(&buf, s);
    if (length < 0) {
      CAMLreturn(Val_none);
    }
    ret = caml_alloc_string(length);
    memcpy(Bytes_val(ret), buf, length);

    OPENSSL_free(buf);

    CAMLreturn(caml_alloc_some(ret));
}

CAMLprim value ml_cert_get_issuer(value crt, value vname) {
    CAMLparam2(crt, vname);
    CAMLlocal1(ret);

    X509 *cert = Cert_val(crt);
    const char *name = String_val(vname);
    int nid = OBJ_txt2nid(name);

    const X509_NAME *issuer = X509_get_issuer_name(cert);
    int idx = X509_NAME_get_index_by_NID(issuer, nid, -1);
    if (idx < 0) {
        CAMLreturn(Val_none);
    }

    const X509_NAME_ENTRY *entry = X509_NAME_get_entry(issuer, idx);
    if (!entry) {
      CAMLreturn(Val_none);
    }
    const ASN1_STRING *s = X509_NAME_ENTRY_get_data(entry);
    if (!s) {
      CAMLreturn(Val_none);
    }
    unsigned char *buf = NULL;
    int length = ASN1_STRING_to_UTF8(&buf, s);
    if (length < 0) {
      CAMLreturn(Val_none);
    }

    ret = caml_alloc_string(length);
    memcpy(Bytes_val(ret), buf, length);

    OPENSSL_free(buf);

    CAMLreturn(caml_alloc_some(ret));
}

CAMLprim value ml_cert_get_not_after(value crt) {
    CAMLparam1(crt);

    X509 *cert = Cert_val(crt);
    const ASN1_TIME *t = X509_get0_notAfter(cert);
    struct tm tm = {0};
    if (!ASN1_TIME_to_tm(t, &tm)) {
        ml_ssl_raise_error_string("invalid cert notAfter time");
    }
    time_t time = mktime(&tm);

    CAMLreturn(caml_copy_double((double)time));
}

CAMLprim value ml_cert_get_not_before(value crt) {
    CAMLparam1(crt);

    X509 *cert = Cert_val(crt);
    const ASN1_TIME *t = X509_get0_notBefore(cert);
    struct tm tm = {0};
    if (!ASN1_TIME_to_tm(t, &tm)) {
        ml_ssl_raise_error_string("invalid cert notBefore time");
    }
    time_t time = mktime(&tm);

    CAMLreturn(caml_copy_double((double)time));
}

CAMLprim value ml_cert_get_alt_names(value crt) {
    CAMLparam1(crt);

    CAMLlocal2(array, v);

    X509 *cert = Cert_val(crt);

    STACK_OF(GENERAL_NAME) *names = NULL;
    names = X509_get_ext_d2i(cert, NID_subject_alt_name, NULL, NULL);

    if (!names) {
        return caml_atom(0);
    }

    int count = sk_GENERAL_NAME_num(names);

    array = caml_alloc(count, 0);

    for (int i = 0; i < count; i++) {
        GENERAL_NAME *name = sk_GENERAL_NAME_value(names, i);
        switch (name->type) {
            case GEN_EMAIL:
            case GEN_DNS:
            case GEN_URI: {
                unsigned char *utf8 = NULL;
                int len = ASN1_STRING_to_UTF8(&utf8, name->d.dNSName);
                v = caml_alloc_string(len);
                memcpy(Bytes_val(v), utf8, len);
                Store_field(array, i, v);
                OPENSSL_free(utf8);
                break;
            }
            default: {
                // TODO: don't do this
                BIO *b = BIO_new(BIO_s_mem());
                GENERAL_NAME_print(b, name);
                char *s = NULL;
                int len = BIO_get_mem_data(b, &s);
                v = caml_alloc_initialized_string(len, s);
                Store_field(array, i, v);
                BIO_free(b);
                break;
            }
        }
    }

    GENERAL_NAMES_free(names);

    CAMLreturn(array);
}

#define Cert_store_val(v) *((X509_STORE **)Data_custom_val(v))

static void ml_cert_store_finalize(value v)
{
    X509_STORE *key = Cert_store_val(v);
    if (key != NULL)
    {
        X509_STORE_free(key);
    }
}

static struct custom_operations cert_store_ops = {
    .identifier = "ml_cert_store",
    .finalize = ml_cert_store_finalize,
    .compare = custom_compare_default,
    .hash = custom_hash_default,
    .serialize = custom_serialize_default,
    .deserialize = custom_deserialize_default,
};

CAMLprim value ml_cert_store_create() {
    CAMLparam0();
    CAMLlocal1(cert_store);
    cert_store = caml_alloc_custom(&cert_store_ops, sizeof(X509_STORE *), 0, 1);
    Cert_store_val(cert_store) = X509_STORE_new();
    CAMLreturn(cert_store);
}

CAMLprim value ml_cert_store_add(value store, value cert) {
    CAMLparam2(store, cert);

    if (!X509_STORE_add_cert(Cert_store_val(store), Cert_val(cert))) {
        ml_ssl_raise_error_string("Failed to add certificate to cert store");
    }

    CAMLreturn(Val_unit);
}