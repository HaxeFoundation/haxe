package unit.issues;

import haxe.io.FPHelper;

class Issue13283 extends unit.Test {
	static inline final ZERO = 0.;

	#if !(lua && !(lua_ver >= 5.2 || lua_jit)) // Lua 5.1 merges 0. and -0. constants
	// constants the compiler can fold
	function testCompileTime() {
		var zero = 0.;
		eq(1, sign(-zero));
		eq(1, sign(-ZERO));
		eq(1, sign(negInline(0.)));
		eq(1, sign(negInline(0)));
		eq(0, sign(-(-zero)));
		eq(0, sign(negInline(-0.)));
		eq(-1.5, -(1.5));

		#if (static && !flash) // no Single type on dynamic targets and flash
		eq(1, signSingle(negInlineSingle(0)));
		#end
	}

	// x + 0 can't be simplified to x: -0. + 0. should be +0.
	function testAddZero() {
		var negZero = Std.parseFloat("-0");
		eq(0, sign(0 + negZero));
		eq(0, sign(negZero + 0));
		eq(0, sign(0. + negZero));
		eq(0, sign(negZero + 0.));
		eq(0, sign(negZero - -0.));

		// non-regression
		eq(1, sign(negZero - 0));
		eq(1, sign(negZero - 0.));
		eq(1, sign(negZero + -0.));
		eq(1, sign(-0. + negZero));
	}
	#end

	// runtime values, so the compiler can't fold the negations
	function testRuntime() {
		var zero = Std.parseFloat("0");
		var negZero = Std.parseFloat("-0");
		eq(0, sign(zero));
		eq(1, sign(negZero));

		// -(+0.) must be -0.
		eq(1, sign(neg(zero)));
		eq(1, sign(-zero));
		var arr = [1.];
		arr[0] = -zero;
		eq(1, sign(arr[0]));
		var o = {v: 1.};
		o.v = -zero;
		eq(1, sign(o.v));
		eq(0, sign(-neg(zero)));

		// non-regression
		eq(0, sign(neg(negZero)));
		eq(-1.5, neg(1.5));
		eq(2.25, neg(-2.25));
		eq(Math.NEGATIVE_INFINITY, neg(Math.POSITIVE_INFINITY));
		t(Math.isNaN(neg(Math.NaN)));

		// negation under register pressure
		eq(1, sign(negSpill(zero)));
		eq(0, sign(negSpill(negZero)));
		eq(-1.5, negSpill(1.5));

		// negation flips the sign bit, NaN included
		#if !(lua && !(lua_ver >= 5.3)) // genlua emits an unused NaN local as a bare (0/0), invalid Lua
		var nan = Math.NaN;
		#end
		#if !(neko || php) // -x is x * -1 there, which keeps the sign of NaN
		#if !(lua && !(lua_ver >= 5.3)) // no string.pack before Lua 5.3 and in LuaJIT: FPHelper can't read the sign of NaN
		eq(1 - sign(nan), sign(neg(nan)));
		#end
		#end

		#if (static && !flash) // no Single type on dynamic targets and flash
		var szero:Single = zero;
		eq(1, signSingle(negSingle(szero)));
		eq(0, signSingle(negSingle(negSingle(szero))));
		eq(-1.5, (negSingle(1.5) : Float));
		var snan:Single = nan;
		eq(1 - signSingle(snan), signSingle(negSingle(snan)));
		eq(1, signSingle(negSpillSingle(szero)));
		eq(-1.5, (negSpillSingle(1.5) : Float));
		#end
	}

	static var sink = 0.;

	static function sign(v:Float):Int {
		return FPHelper.doubleToI64(v).high >>> 31;
	}

	static function neg(v:Float):Float {
		return -v;
	}

	static inline function negInline(v:Float):Float {
		return -v;
	}

	static function opaque() {
		sink += 1;
	}

	// More floats live across a call than there are callee-saved registers,
	// each read twice so that n (read twice too) can't steal one: n is spilled.
	// Reading sink keeps the analyzer from moving them after opaque().
	static function negSpill(v:Float):Float {
		var x0 = v + sink, x1 = v + sink + 1, x2 = v + sink + 2, x3 = v + sink + 3;
		var x4 = v + sink + 4, x5 = v + sink + 5, x6 = v + sink + 6, x7 = v + sink + 7;
		var x8 = v + sink + 8, x9 = v + sink + 9, x10 = v + sink + 10, x11 = v + sink + 11;
		var n = -v;
		opaque();
		sink = x0 + x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10 + x11 + n;
		sink = x0 * x1 * x2 * x3 * x4 * x5 * x6 * x7 * x8 * x9 * x10 * x11;
		return n;
	}

	#if (static && !flash) // no Single type on dynamic targets and flash
	static function signSingle(v:Single):Int {
		return FPHelper.floatToI32(v) >>> 31;
	}

	static function negSingle(v:Single):Single {
		return -v;
	}

	static inline function negInlineSingle(v:Single):Single {
		return -v;
	}

	static function negSpillSingle(v:Single):Single {
		var x0:Single = v + sink, x1:Single = v + sink + 1, x2:Single = v + sink + 2, x3:Single = v + sink + 3;
		var x4:Single = v + sink + 4, x5:Single = v + sink + 5, x6:Single = v + sink + 6, x7:Single = v + sink + 7;
		var x8:Single = v + sink + 8, x9:Single = v + sink + 9, x10:Single = v + sink + 10, x11:Single = v + sink + 11;
		var n = -v;
		opaque();
		sink = x0 + x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10 + x11 + n;
		sink = x0 * x1 * x2 * x3 * x4 * x5 * x6 * x7 * x8 * x9 * x10 * x11;
		return n;
	}
	#end
}
