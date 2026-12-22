package unit.issues;

#if jvm
using jvm.NativeTools;

@:annotation("RUNTIME")
interface Issue13269Annotation {
	function value():Float;
}
#end

class Issue13269 extends unit.Test {
	// cppia: https://github.com/HaxeFoundation/hxcpp/pull/1476; Lua 5.1 merges -0. with 0.
	#if !(cppia || (lua && !(lua_ver >= 5.2 || lua_jit)))
	function test() {
		var zero = 0.;
		var negZero = -0.;
		// atan2 tells the sign of zero without dividing by it
		feq(0, Math.atan2(0, zero));
		feq(Math.PI, Math.atan2(0, negZero));
		feq(0, Math.atan2(0, zeroDefault()));
		#if !cpp // optional args are boxed: https://github.com/HaxeFoundation/hxcpp/pull/1476
		feq(Math.PI, Math.atan2(0, negZeroDefault()));
		#end
	}

	static function negZeroDefault(x = -0.) {
		return x;
	}

	static function zeroDefault(x = 0.) {
		return x;
	}
	#end

	#if jvm
	function testAnnotation() {
		feq(0, Math.atan2(0, annotationValue("zeroAnnotated")));
		feq(Math.PI, Math.atan2(0, annotationValue("negZeroAnnotated")));
	}

	static function annotationValue(method:String):Float {
		var a:Issue13269Annotation = cast Issue13269.native().getDeclaredMethod(method).getAnnotation(cast Issue13269Annotation.native());
		return a.value();
	}

	@:strict(unit.issues.Issue13269Annotation({value: -0.0}))
	static function negZeroAnnotated() {}

	@:strict(unit.issues.Issue13269Annotation({value: 0.0}))
	static function zeroAnnotated() {}
	#end
}
