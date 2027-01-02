package unit.issues;

class Issue13293 extends unit.Test {
	static function run<T>(f:() -> Void, v:T):T {
		f();
		return v;
	}

	function testCompoundAssign() {
		var s = 0;
		final x = run(() -> s = 10, 1);
		s += x;
		eq(s, 11);
	}

	function testAssign() {
		var s = 0;
		final x = run(() -> s = 10, 1);
		s = s + x;
		eq(s, 11);
	}

	function testString() {
		var s = "";
		final x = run(() -> s = "a", "b");
		s += x;
		eq(s, "ab");
	}

	function testNotCaptured() {
		function addTwice(s:Int) {
			final x = s += 4;
			s += x;
			return s;
		}
		eq(addTwice(3), 14);
	}
}
