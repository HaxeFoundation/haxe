open Mbedtls

exception Error of string
exception Verify_error of string

let handle_error r =
    if r < 0 then raise (Error (mbedtls_strerror r))

module Certificate = struct
    type t = mbedtls_x509_crt

    let from_file file =
        let crt = mbedtls_x509_crt_init () in
        handle_error(mbedtls_x509_crt_parse_file crt file);
        crt

    let from_path path =
        let crt = mbedtls_x509_crt_init () in
        handle_error(mbedtls_x509_crt_parse_path crt path);
        crt

    let from_string data = 
        let crt = mbedtls_x509_crt_init () in
        handle_error(mbedtls_x509_crt_parse crt (Bytes.of_string data));
        crt

    let load_defaults () =
        let crt = mbedtls_x509_crt_init () in
        begin if hx_cert_load_defaults crt <> 0 then
            let cert_paths = [
                "/etc/ssl/certs/ca-certificates.crt"; (* Debian/Ubuntu/Gentoo etc. *)
                "/etc/pki/tls/certs/ca-bundle.crt"; (* Fedora/RHEL *)
                "/etc/ssl/ca-bundle.pem"; (* OpenSUSE *)
                "/etc/pki/tls/cacert.pem"; (* OpenELEC *)
                "/etc/ssl/certs"; (* SLES10/SLES11 *)
                "/system/etc/security/cacerts"; (* Android *)
                "/usr/local/share/certs/ca-root-nss.crt"; (* FreeBSD/DragonFly *)
                "/etc/ssl/cert.pem"; (* OpenBSD *)
                "/etc/openssl/certs/ca-certificates.crt"; (* NetBSD *)
            ] in
            List.iter (fun path ->
                if Sys.file_exists path then begin
                    if Sys.is_directory path then
                        handle_error (mbedtls_x509_crt_parse_path crt path)
                    else handle_error (mbedtls_x509_crt_parse_file crt path)
                end
            ) cert_paths
        end;
        crt

    let get_alt_names crt = hx_cert_get_alt_names crt
    let get_not_before crt = hx_cert_get_notbefore crt
    let get_not_after crt = hx_cert_get_notafter crt
    let get_issuer crt name = hx_cert_get_issuer crt name
    let get_subject crt name = hx_cert_get_subject crt name
    let next crt = mbedtls_x509_next crt
    let add_pem crt pem =
        handle_error(mbedtls_x509_crt_parse crt (Bytes.of_string pem))
    let add_der crt der =
        handle_error(mbedtls_x509_crt_parse crt der)
end

module Key = struct
    type t = mbedtls_pk_context

    let load_file file is_public pass =
        let key = mbedtls_pk_init () in
        if Option.value is_public ~default: false then
            handle_error(mbedtls_pk_parse_public_keyfile key file)
        else
            handle_error(mbedtls_pk_parse_keyfile key file pass (Rng.rng));
        key

    let parse data is_public pass =
        let key = mbedtls_pk_init () in
        if is_public then
            handle_error(mbedtls_pk_parse_public_key key data)
        else
            handle_error(mbedtls_pk_parse_key key data pass (Rng.rng));
        key

    let read_pem data is_public pass =
        parse (Bytes.of_string data) is_public pass

    let read_der data is_public =
        parse data is_public None
end

module Digest = struct
  type algorithm =
    | MD5
    | SHA1
    | SHA224
    | SHA256
    | SHA384
    | SHA512
    | RIPEMD160

    let make data alg = raise (Error "unimplemented")
    let sign data key alg = raise (Error "unimplemented")
    let verify data signature key alg = raise (Error "unimplemented")
end

module Config = struct
    type t = mbedtls_ssl_config

    type verify_mode = None | Optional | Required 

    let create is_server =
        let conf = mbedtls_ssl_config_init () in
        handle_error(mbedtls_ssl_config_defaults conf (if is_server then 1 else 0) 0 0);
        mbedtls_ssl_config_rng conf Rng.rng;
        conf

    let set_verify_mode conf verify_mode =
        mbedtls_ssl_config_authmode conf (match verify_mode with | None -> 0 | Optional -> 1 | Required -> 2)

    let set_ca_chain conf crt =
        mbedtls_ssl_conf_ca_chain conf crt
end

module Connection = struct
    type t = mbedtls_ssl_context

    let create conf =
        let ctx = mbedtls_ssl_init () in
        handle_error(mbedtls_ssl_setup ctx conf);
        ctx

    let set_bio conn v send recv =
        mbedtls_ssl_set_bio conn v send recv

    let supports_set_socket = false
    let set_socket conn socket = failwith "Unimplemented"
    
    let handshake conn =
        mbedtls_ssl_handshake conn

    let read conn buf pos len =
        mbedtls_ssl_read conn buf pos len

    let write conn buf pos len =
        mbedtls_ssl_write conn buf pos len

    let get_peer_certificate conn =
        mbedtls_ssl_get_peer_cert conn

    let set_hostname conn name =
        handle_error (mbedtls_ssl_set_hostname conn name)
end
;;
Callback.register_exception "haxe_ssl_openssl_error" (Error "");
Callback.register_exception "haxe_ssl_openssl_verify_error" (Verify_error "")