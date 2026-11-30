package cases.display;

class CallTypeArguments extends DisplayTestCase {
	/**
		class Main {
			static function make<T>():Array<T> return [];
			static function main() {
				make.<{-1-}
			}
		}
		typedef MyType = Int;
	**/
	function testEmpty(_) {
		eq(true, hasToplevel(toplevel(1), "type", "MyType"));
	}

	/**
		class Main {
			static function make<T>():Array<T> return [];
			static function main() {
				make.<Arr{-1-}>();
			}
		}
	**/
	function testPartial(_) {
		eq(true, hasToplevel(toplevel(1), "type", "Array"));
	}

	/**
		class Main {
			static function pair<A, B>(a:A, b:B):Void {}
			static function main() {
				pair.<Int, {-1-}
			}
		}
		typedef MyType = Int;
	**/
	function testSecond(_) {
		eq(true, hasToplevel(toplevel(1), "type", "MyType"));
	}

	/**
		class Main {
			static function id<T>(x:T):T return x;
			static function main() {
				id.<Float>({-1-}
			}
		}
	**/
	function testSignature(_) {
		eq("(x:Float):Float", signature(1).signatures[0].label);
	}

	/**
		class Box<T> {
			public function new() {}
			public function map<U>(f:T->U):Box<U> return null;
		}
		class Main {
			static function main() {
				new Box<Int>().map.<String>({-1-}
			}
		}
	**/
	function testSignatureInstance(_) {
		eq("(f:(Int -> String)):Box<String>", signature(1).signatures[0].label);
	}

	/**
		class Main {
			static function pair<A, B>(a:A, b:B):Void {}
			static function main() {
				pair.<Int>({-1-}
			}
		}
	**/
	function testSignatureWrongCount(_) {
		eq("(a:Unknown<0>, b:Unknown<0>):Void", signature(1).signatures[0].label);
	}

	/**
		abstract Wrap<T>(Array<T>) {
			public function new(v:T) this = [v];
			public function first<U>(f:T->U):U return f(this[0]);
		}
		class Main {
			static function main() {
				new Wrap(1).first.<String>({-1-}
			}
		}
	**/
	function testSignatureAbstract(_) {
		eq("(f:(Int -> String)):String", signature(1).signatures[0].label);
	}

	/**
		using Main.Ext;
		class Ext {
			public static function convert<A, B>(a:Array<A>, f:A->B):Array<B> return null;
		}
		class Main {
			static function main() {
				[1].convert.<Int, String>({-1-}
			}
		}
	**/
	function testSignatureUsing(_) {
		eq("(f:(Int -> String)):Array<String>", signature(1).signatures[0].label);
	}
}
