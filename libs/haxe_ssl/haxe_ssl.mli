exception Error of string
exception Verify_error of string

module Key : sig
  type t

  val load_file : string -> bool option -> string option -> t
  val read_pem : string -> bool -> string option -> t
  val read_der : bytes -> bool -> t
end

module Digest : sig
  type algorithm =
    | MD5
    | SHA1
    | SHA224
    | SHA256
    | SHA384
    | SHA512
    | RIPEMD160

  val make : bytes -> algorithm -> bytes
  val sign : bytes -> Key.t -> algorithm -> bytes
  val verify : bytes -> bytes -> Key.t -> algorithm -> bool
end

module Certificate : sig
  type t

  val from_file : string -> t
  (** Load a certificate chain from a file *)

  val from_path : string -> t
  (** Load certificates from a directory *)

  val from_string : string -> t
  (** Load a certificate from a string *)

  val load_defaults : unit -> t

  val get_alt_names : t -> string array

  val get_not_before : t -> float

  val get_not_after : t -> float

  val get_issuer : t -> string -> string option

  val get_subject : t -> string -> string option

  val next : t -> t option

  val add_pem : t -> string -> unit
  val add_der : t -> bytes -> unit
end

module Config : sig
  type t

  type verify_mode = None | Optional | Required 

  val create : bool -> t
  val set_verify_mode : t -> verify_mode -> unit
  val set_ca_chain : t -> Certificate.t -> unit
end

module Connection : sig
  type t

  val create : Config.t -> t

  val set_bio : t -> 'a -> ('a -> bytes -> int) -> ('a -> bytes -> int) -> unit
  val supports_set_socket : bool
  val set_socket : t -> Unix.file_descr -> unit
  val set_hostname : t -> string -> unit

  val handshake : t -> bool

  val read : t -> bytes -> int -> int -> int
  val write : t -> bytes -> int -> int -> int

  val get_peer_certificate : t -> Certificate.t option
end