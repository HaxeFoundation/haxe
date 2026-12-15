package unit.issues;

class Issue13269 extends unit.Test {
	// cppia: https://github.com/HaxeFoundation/hxcpp/pull/1476; Lua 5.1 merges -0. with 0.
	#if !(cppia || (lua && !(lua_ver >= 5.2 || lua_jit)))
	function test() {
		var zero = 0.;
		var negZero = -0.;
		// atan2 tells the sign of zero without dividing by it
		feq(0, Math.atan2(0, zero));
		feq(Math.PI, Math.atan2(0, negZero));
	}
	#end
}
