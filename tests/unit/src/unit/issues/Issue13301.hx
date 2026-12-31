package unit.issues;

import haxe.crypto.Sha224;
import haxe.io.Bytes;

class Issue13301 extends Test {
	function testMake() {
		eq("d14a028c2a3a2bc9476102bb288234c415a2b01f828ea62ac5b3e42f", make(""));
		eq("23097d223405d8228642a477bda255b32aadbce4bda0b3f7e36c9da7", make("616263"));
		eq("33dd9448e5538d16ddc6df32dd7f16240cac6cb5238c1c22cb33ae66", make("c3a9"));
		eq("c59633bc479e7da3318d9f603afb1c494195e5e11630cac0e36d3758", make("80"));
		eq("fd996937c7cb7694bf16d5dc3da760b9004e720536cf12f690c3e816", make("00ff80fe"));
	}

	#if target.unicode
	function testEncode() {
		eq("d7967c5f27bd6868e276647583c55ab09d5f45b40610a3d9c6d91b90", Sha224.encode("éあ😂"));
	}
	#end

	static function make(hex:String) {
		return Sha224.make(Bytes.ofHex(hex)).toHex();
	}
}
