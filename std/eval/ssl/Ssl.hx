package eval.ssl;

import haxe.io.Bytes;

extern class Ssl {
    function new(conf: Config): Void;

    /**
        Return `true` when the handshake is completed, and `false` when the socket is blocked 
    **/
    function handshake(): Bool;
    function setSocket(sock: eval.vm.NativeSocket): Void;
    function setHostname(name: String): Void;
    function getPeerCertificate(): sys.ssl.Certificate;
	function read(buf:Bytes, pos:Int, len:Int):Int;
	function write(buf:Bytes, pos:Int, len:Int):Int;
}