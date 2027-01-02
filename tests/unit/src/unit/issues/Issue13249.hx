package unit.issues;

private class Base {
	public function new() {}

	public function scale(x:Float = 2.0):Float {
		return x;
	}

	public function shift(?x:Float = 1.0):Float {
		return x;
	}
}

private class Child extends Base {
	override public function scale(x:Float = 5.0):Float {
		return x * 10;
	}

	override public function shift(?x:Float):Float {
		return x == null ? -1 : x;
	}
}

private class Captures extends Base {
	override public function scale(x:Float = 5.0):Float {
		var f = () -> x * 10;
		return f();
	}
}

private class Mutates extends Base {
	override public function scale(x:Float = 5.0):Float {
		var f = () -> x += 1;
		f();
		return x;
	}
}

private class CapturingBase {
	public function new() {}

	public function scale(x:Float = 2.0):Float {
		var f = () -> x;
		return f();
	}
}

private class PlainChild extends CapturingBase {
	override public function scale(x:Float = 3.0):Float {
		return x * 10;
	}
}

private interface Scaler {
	function scaleBy(?x:Float):Float;
}

private class ScalerImpl implements Scaler {
	public function new() {}

	public function scaleBy(?x:Float = 3.0):Float {
		return 1 / x;
	}
}

#if (cpp && !cppia)
@:cppFileCode("#include <type_traits>")
#end
class Issue13249 extends Test {
	static function inverse(x:Float = 2.0):Float {
		return 1 / x;
	}

	static function inverseOptional(?x:Float = 2.0):Float {
		return 1 / x;
	}

	static function plusOne(n:Int = 1):Int {
		return n + 1;
	}

	static function negate(b:Bool = true):Bool {
		return !b;
	}

	function inverseOf(x:Float = 2.0):Float {
		return 1 / x;
	}

	#if cpp
	function test() {
		// A Float, Int or Bool argument with a constant default isn't taken as Dynamic, so passing a number allocates nothing (cppia boxes it still).
		// The check is that it isn't Dynamic, whatever type it takes instead.
		#if !cppia
		untyped __cpp__('static_assert(!std::is_same<decltype(&::unit::issues::Issue13249_obj::inverse), Float (*)(::Dynamic)>::value, "inverse takes its Float as Dynamic")');
		untyped __cpp__('static_assert(!std::is_same<decltype(&::unit::issues::Issue13249_obj::inverseOf), Float (::unit::issues::Issue13249_obj::*)(::Dynamic)>::value, "inverseOf takes its Float as Dynamic")');
		untyped __cpp__('static_assert(!std::is_same<decltype(&::unit::issues::Issue13249_obj::plusOne), int (*)(::Dynamic)>::value, "plusOne takes its Int as Dynamic")');
		untyped __cpp__('static_assert(!std::is_same<decltype(&::unit::issues::Issue13249_obj::negate), bool (*)(::Dynamic)>::value, "negate takes its Bool as Dynamic")');
		#end
		eq(2, plusOne());
		eq(5, plusOne(4));
		f(negate());
		t(negate(false));
		eq(0.25, inverse(4));
		eq(0.4, inverseOf(2.5));
		eq(0.5, inverse());
		eq(0.5, inverseOptional());
		eq(0.5, inverseOf());
		// A null takes the default, called directly or through a function value.
		eq(0.5, inverseOptional(null));
		var f:Dynamic = inverseOptional;
		eq(0.5, f(null));
		eq(0.5, f());
		var g:Dynamic = inverse;
		eq(0.5, g(null));
		eq(0.5, Reflect.callMethod(this, Reflect.field(this, "inverseOf"), [null]));
		// Overrides with another default or none, and an interface's method, take their own.
		var base:Base = new Child();
		eq(50.0, base.scale());
		eq(-10.0, base.scale(-1));
		eq(-1.0, base.shift());
		eq(4.0, base.shift(4));
		eq(1.0, new Base().shift());
		// An override capturing its argument in a closure, or overriding a method that does, takes it as the method it overrides does.
		var captures:Base = new Captures();
		eq(50.0, captures.scale());
		eq(-10.0, captures.scale(-1));
		var mutates:Base = new Mutates();
		eq(6.0, mutates.scale());
		eq(0.0, mutates.scale(-1));
		var plain:CapturingBase = new PlainChild();
		eq(30.0, plain.scale());
		eq(2.0, new CapturingBase().scale());
		eq(-1.0, new CapturingBase().scale(-1));
		var scaler:Scaler = new ScalerImpl();
		eq(1 / 3, scaler.scaleBy());
		var d:Dynamic = new Child();
		eq(50.0, d.scale());
		eq(-1.0, d.shift());
	}
	#end
}
