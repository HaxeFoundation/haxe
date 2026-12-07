package unit.issues;

class Issue13260 extends unit.Test {
	static function negate<T:Float>(v:T):T
		return -v;

	function test() {
		feq(-2.5, negate(2.5));
		eq(-3, negate(3));
	}
}
