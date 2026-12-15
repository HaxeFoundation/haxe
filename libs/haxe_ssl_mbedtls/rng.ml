let rng = Mbedtls.mbedtls_ctr_drbg_init ()
let entropy = Mbedtls.mbedtls_entropy_init ()

;;
Mbedtls.mbedtls_ctr_drbg_seed rng entropy None