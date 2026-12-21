package unit.issues;

class Issue13269 extends unit.Test {
	#if !(jvm || flash || lua || cppia || (hl && hl_ver < version("2.0.0"))) // #13270
	function test() {
		var zero = 0.;
		var negZero = -0.;
		// atan2 tells the sign of zero without dividing by it
		feq(0, Math.atan2(0, zero));
		feq(Math.PI, Math.atan2(0, negZero));
	}
	#end
}
