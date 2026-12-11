open EvalHash
open EvalValue
open EvalEncode
open EvalDecode
open EvalExceptions
open Haxe_ssl

let as_cert vthis = match vthis with
	| VInstance {ikind = ISslCertificate i} -> i
	| _ -> unexpected_value vthis "sys.ssl.Certificate"
let encode_cert crt =
	encode_instance key_sys_ssl_Certificate ~kind:(ISslCertificate crt)

let decode_digest_algorithm alg = match decode_string alg with 
	| "MD5" -> Digest.MD5
	| "SHA1" -> Digest.SHA1
	| "SHA224" -> Digest.SHA224
	| "SHA256" -> Digest.SHA256
	| "SHA384" -> Digest.SHA384
	| "SHA512" -> Digest.SHA512
	| "RIPEMD160" -> Digest.RIPEMD160
	| _ -> unexpected_value alg "sys.ssl.DigestAlgorithm"

let as_key vthis = match vthis with
	| VInstance {ikind = ISslKey i} -> i
	| _ -> unexpected_value vthis "sys.ssl.Key"
let encode_key key = encode_instance key_sys_ssl_Key ~kind:(ISslKey key)
let as_connection vthis = match vthis with
	| VInstance {ikind = ISslConnection i} -> i
	| _ -> unexpected_value vthis "eval.ssl.Ssl"
let encode_connection conn = encode_instance key_eval_ssl_Ssl ~kind:(ISslConnection conn)

let decode_verify_mode v = match decode_int v with
	| 0 -> Config.Required
	| 1 -> Config.Optional
	| 2 -> Config.None
	| _ -> unexpected_value v "eval.ssl.Config.VerifyMode"

let as_config vthis = match vthis with
	| VInstance {ikind = ISslConfig i} -> i
	| _ -> unexpected_value vthis "eval.ssl.Config"
let encode_config conf = encode_instance key_eval_ssl_Config ~kind:(ISslConfig conf)

let as_socket vthis = match vthis with
	| VInstance {ikind = ISocket sock} -> sock
	| _ -> unexpected_value vthis "NativeSocket"

let raise_ssl s = EvalContext.exc_string s

let init_constructors add =
	add key_eval_ssl_Config
		(fun args ->
			match args with [is_server] -> encode_config (Config.create (decode_bool is_server)) | _ -> Globals.die "" __LOC__
		);
	add key_eval_ssl_Ssl
		(fun args ->
			match args with [conf] -> encode_connection (Connection.create (as_config conf)) | _ -> Globals.die "" __LOC__
		)

let init_fields init_fields builtins =
	let socket_send socket bytes =
		Unix.send socket bytes 0 (Bytes.length bytes) []
	in
	let socket_receive socket bytes =
		Unix.recv socket bytes 0 (Bytes.length bytes) []
	in
	let native_cert this =
		as_cert this
	in
	init_fields builtins (["sys";"ssl"],"Certificate") [
		"loadFile",vfun1 (fun file ->
			encode_cert (try Certificate.from_file (Vfs.resolve (decode_string file)) with Haxe_ssl.Error e -> raise_ssl e)
		);
		"loadPath",vfun1 (fun path ->
			encode_cert (try Certificate.from_path (Vfs.resolve (decode_string path)) with Haxe_ssl.Error e -> raise_ssl e)
		);
		"fromString",vfun1 (fun str ->
			encode_cert (try Certificate.from_string (decode_string str) with Haxe_ssl.Error e -> raise_ssl e)
		);
		"loadDefaults",vfun0 (fun () -> encode_cert (try Certificate.load_defaults () with Haxe_ssl.Error e -> raise_ssl e))
	] [
		"get_commonName",vifun0 (fun this ->
			let x509_crt = native_cert this in
			match Certificate.get_subject x509_crt "CN" with
			| Some s -> encode_string s
			| None -> vnull
		);
		"get_altNames",vifun0 (fun this ->
			let x509_crt = native_cert this  in
			let a = Certificate.get_alt_names x509_crt in
			VArray (EvalArray.create (Array.map encode_string a))
		);
		"get_notAfter",vifun0 (fun this ->
			let x509_crt = native_cert this  in
			let f = Certificate.get_not_after x509_crt in
			encode_instance key_Date ~kind:(IDate f)
		);
		"get_notBefore",vifun0 (fun this ->
			let x509_crt = native_cert this in
			let f = Certificate.get_not_before x509_crt in
			encode_instance key_Date ~kind:(IDate f)
		);
		"issuer",vifun1 (fun this field ->
			let x509_crt = native_cert this in
			match Certificate.get_issuer x509_crt (decode_string field) with
			| Some s -> encode_string s
			| None -> vnull
		);
		"subject",vifun1 (fun this field ->
			let x509_crt = native_cert this in
			match Certificate.get_subject x509_crt (decode_string field) with
			| Some s -> encode_string s
			| None -> vnull
		);
		"next",vifun0 (fun this ->
			let crt = native_cert this in
			match Certificate.next crt with
			 | Some crt -> encode_instance key_sys_ssl_Certificate ~kind:(ISslCertificate crt)
			 | None -> vnull
		);
		"add",vifun1 (fun this pem ->
			let crt = native_cert this in
			(try Certificate.add_pem crt (decode_string pem) with Haxe_ssl.Error e -> raise_ssl e);
			vnull
		);
		"addDER",vifun1 (fun this der ->
			let crt = native_cert this in
			(try Certificate.add_der crt (decode_bytes der) with Haxe_ssl.Error e -> raise_ssl e);
			vnull
		);
	];
	init_fields builtins (["sys"; "ssl"],"Digest") [
		"make",vfun2 (fun data alg ->
			let data = decode_bytes data in
			let alg = decode_digest_algorithm alg in
			encode_bytes (try Digest.make data alg with Haxe_ssl.Error e -> raise_ssl e)
		);
		"sign",vfun3 (fun data privKey alg ->
			let data = decode_bytes data in
			let privKey = as_key privKey in
			let alg = decode_digest_algorithm alg in
			encode_bytes (try Digest.sign data privKey alg with Haxe_ssl.Error e -> raise_ssl e)
		);
		"verify",vfun4 (fun data signature key alg ->
			let data = decode_bytes data in
			let signature = decode_bytes signature in
			let key = as_key key in
			let alg = decode_digest_algorithm alg in
			vbool (try Digest.verify data signature key alg with Haxe_ssl.Error e -> raise_ssl e)
		);
	] [];
	init_fields builtins (["sys"; "ssl"], "Key") [
		"loadFile", vfun3 (fun file isPublic pass ->
			let file = Vfs.resolve (decode_string file) in
			let isPublic = decode_optional decode_bool isPublic in
			let pass = decode_optional decode_string pass in
			encode_key (try Key.load_file file isPublic pass with Haxe_ssl.Error e -> raise_ssl e)
		);
		"readPEM", vfun3 (fun data isPublic pass ->
			let file = decode_string data in
			let isPublic = decode_bool isPublic in
			let pass = decode_optional decode_string pass in
			encode_key (try Key.read_pem file isPublic pass with Haxe_ssl.Error e -> raise_ssl e)
		);
		"readDER", vfun2 (fun data isPublic ->
			let data = decode_bytes data in
			let isPublic = decode_bool isPublic in
			encode_key (try Key.read_der data isPublic with Haxe_ssl.Error e -> raise_ssl e)
		);
	] [];
	init_fields builtins (["eval"; "ssl"], "Config") [] [
		"setVerifyMode", vifun1 (fun vthis mode ->
			let conf = as_config vthis in
			let mode = decode_verify_mode mode in
			Config.set_verify_mode conf mode;
			vnull
		);
		"setCa", vifun1 (fun vthis ca ->
			let conf = as_config vthis in
			let ca = as_cert ca in
			Config.set_ca_chain conf ca;
			vnull
		);
	];
	init_fields builtins (["eval"; "ssl"], "Ssl") [] [
		"handshake", vifun0 (fun vthis  ->
			let conn = as_connection vthis in
			vbool (try
				Connection.handshake conn
			with
				| Haxe_ssl.Error s -> raise_ssl s
				| Haxe_ssl.Verify_error s -> EvalContext.exc_string ("Certificate verification failed: " ^ s)
			);
		);
		"setSocket", vifun1 (fun vthis socket ->
			let conn = as_connection vthis in
			let socket = as_socket socket in
			if Connection.supports_set_socket then 
				Connection.set_socket conn socket
			else Connection.set_bio conn socket socket_send socket_receive;
			vnull
		);
		"setHostname", vifun1 (fun vthis name ->
			let conn = as_connection vthis in
			let name = decode_string name in
			Connection.set_hostname conn name;
			vnull
		);
		"getPeerCertificate", vifun0 (fun vthis  ->
			let conn = as_connection vthis in
			encode_nullable encode_cert (Connection.get_peer_certificate conn)
		);
		"read", vifun3 (fun vthis buf pos len ->
			let conn = as_connection vthis in
			let buf = decode_bytes buf in
			let pos = decode_int pos in
			let len = decode_int len in
			vint (try Connection.read conn buf pos len with Haxe_ssl.Error s -> raise_ssl s)
		);
		"write", vifun3 (fun vthis buf pos len ->
			let conn = as_connection vthis in
			let buf = decode_bytes buf in
			let pos = decode_int pos in
			let len = decode_int len in
			vint (try Connection.write conn buf pos len with Haxe_ssl.Error s -> raise_ssl s)
		);
	]