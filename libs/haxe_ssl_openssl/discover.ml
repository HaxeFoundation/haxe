module C = Configurator.V1

let () =
  C.main ~name:"haxe_ssl_openssl" (fun c ->
    let pkg_config = C.Pkg_config.get c in
    let openssl_config =
        if (Sys.getenv_opt "STATICLINK" |> Option.is_some) then {
            C.Pkg_config.cflags = [];
            C.Pkg_config.libs = [];
        } else Option.value (Option.bind pkg_config (fun pkgconf ->
            C.Pkg_config.query pkgconf ~package:"openssl"
        )) ~default:{
            C.Pkg_config.cflags = [];
            C.Pkg_config.libs = ["-lssl"; "-lcrypto"];
        }
    in
    C.Flags.write_sexp "flags.sexp" openssl_config.cflags;
    C.Flags.write_sexp "libs.sexp" openssl_config.libs
);