type ctx
type ssl
type cert
type key
type store

external cert_from_bytes : bytes -> cert = "ml_cert_from_bytes"
external certs_from_file : string -> cert list = "ml_cert_from_file"
external certs_from_string : string -> cert list = "ml_cert_from_string"
external cert_get_subject : cert -> string -> string option = "ml_cert_get_subject"
external cert_get_issuer : cert -> string -> string option = "ml_cert_get_issuer"
external cert_get_not_before : cert -> float = "ml_cert_get_not_before"
external cert_get_not_after : cert -> float = "ml_cert_get_not_after"
external cert_get_alt_names : cert -> string array = "ml_cert_get_alt_names"

external create_cert_store : unit -> store = "ml_cert_store_create"
external cert_store_add_cert : store -> cert -> unit = "ml_cert_store_create"

external create_ctx : bool -> ctx = "ml_ssl_ctx_create"
external ctx_set_verify_mode : ctx -> int -> unit = "ml_ssl_ctx_set_verify_mode"
external ctx_set_cert_store : ctx -> store -> unit = "ml_ssl_ctx_set_cert_store"

external create : ctx -> ssl = "ml_ssl_create"
external set_socket : ssl -> Unix.file_descr -> unit = "ml_ssl_set_socket"
external set_bio : ssl -> 'a -> ('a -> bytes -> int) -> ('a -> bytes -> int) -> unit = "ml_ssl_set_bio"
external handshake : ssl -> bool = "ml_ssl_handshake"
external read : ssl -> bytes -> int -> int -> int = "ml_ssl_read"
external write : ssl -> bytes -> int -> int -> int = "ml_ssl_write"
external get_peer_certificate : ssl -> cert option = "ml_ssl_get_peer_certificate"
external set_hostname : ssl -> string -> unit = "ml_ssl_set_hostname"