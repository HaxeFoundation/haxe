package eval.ssl;

enum abstract VerifyMode(Int) {
	var Required = 0;
	var Optional = 1;
	var None = 2;
}

extern class Config {
    function new(is_server: Bool);
    function setVerifyMode(mode:VerifyMode): Void;
    // function setCertificate(cert: sys.ssl.Certificate, key: sys.ssl.Key): Void;
    // function setSniCallback(cb: (name: String) -> Config): Void;
    function setCa(ca: Null<sys.ssl.Certificate>): Void;
}