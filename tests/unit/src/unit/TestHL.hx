package unit;

class Box {
	var value:Dynamic;

	public function new(value:Dynamic) {
		this.value = value;
	}

	public function get<T>():T {
		return value;
	}
}

interface IFoo {}

class Foo implements IFoo {
	public function new() {}
}

class Bar {
	public var val:Int;
}

#if !hl_legacy32 // native hl.I64 and hl.GUID
private class Numbers {
	public var ui8 : hl.UI8;
	public var ui16 : hl.UI16;
	public var i32 : Int;
	public var i64 : hl.I64;
	public var guid : hl.GUID;
	public function new() {
	}
	public function loadInt64( v : hl.I64 ) {
		ui8 = cast v;
		ui16 = cast v;
		i32 = cast v;
		i64 = cast v;
		guid = cast v;
	}
	public function loadInt( v : Int ) {
		ui8 = cast v;
		ui16 = cast v;
		i32 = cast v;
		i64 = cast v;
		guid = cast v;
	}
	public function loadUI16( v : hl.UI16 ) {
		ui8 = cast v;
		ui16 = cast v;
		i32 = cast v;
		i64 = cast v;
		guid = cast v;
	}
	public function loadUI8( v : hl.UI8 ) {
		ui8 = cast v;
		ui16 = cast v;
		i32 = cast v;
		i64 = cast v;
		guid = cast v;
	}
}

private typedef NumbersNull = {
	?nui8 : hl.UI8,
	?nui16 : hl.UI16,
	?ni32 : Int,
	?ni64 : hl.I64,
	?nguid : hl.GUID,
}
@:struct private class DynStruct {
	public var value : Int;
	public function new( value ) {
		this.value = value;
	}
}

private class DynStructHolder {
	@:packed public var s(default,null) : DynStruct;
	public function new() {
	}
}

@:keep private class DynCalls {
	public var guid(default,set) : hl.GUID;
	public var struct(default,set) : DynStruct;
	public function new() {
	}
	function set_guid( v ) return guid = v;
	function set_struct( v ) return struct = v;
	public function retGuid( a : hl.GUID, i : Int, b : hl.GUID ) return i > 0 ? a : b;
	public function retStruct( s : DynStruct ) return s;
	public function retPacked( h : DynStructHolder ) : DynStruct return h.s;
	public function nulls( a : Null<Int>, b : Null<hl.GUID>, c : Null<Float> ) return a == 1 && b == null && c == 2.5;
}
#end

class TestHL extends Test {
	function testRetTypeTP() {
		var box = new Box(new Foo());
		try {
			var bar:Bar = box.get();
			trace(bar.val);
			assert("Expected cast failure");
		} catch(e: haxe.Exception) {
			eq(e.message, "Can't cast unit.Foo to unit.Bar");
		}
	}

	function testRetTypeTPIFace() {
		var foo = new Foo();
		var ifoo: IFoo = foo;
		var box = new Box(ifoo);
		var bar:Foo = box.get();
		// important: eq must not be used as casting the values to dynamic papers over some issues
		t(foo == bar);
	}

	//private function refTest(i:hl.types.Ref<Int>):Void
	//{
		//i *= 2;
	//}

	private function refTestAssign(i:hl.Ref<Int>):Void
	{
		i.set(2);
	}

	public function testRef()
	{
		var i = 10;
		refTestAssign(i);
		eq(i, 2);

		//var i = 10;
		//refTest(i);
		//eq(i, 20);
	}

	public function testRefCaptured() {
		// only read
		var i = 10;
		var get = () -> {
			var r:hl.Ref<Int> = i;
			r.get();
		};
		eq(10, get());

		// modified by the closure
		var i = 10;
		var assign = () -> {
			refTestAssign(i);
			i;
		};
		eq(2, assign());
		eq(2, i);

		// modified after the closure is created
		var i = 10;
		var get = () -> i;
		refTestAssign(i);
		eq(2, get());

		// also modified without a reference
		var i = 10;
		var incr = () -> i++;
		incr();
		refTestAssign(i);
		eq(2, incr());
		eq(3, i);

		// one variable per iteration
		var fl = [];
		for (k in 0...2) {
			var s = "" + k;
			fl.push(() -> {
				var r:hl.Ref<String> = s;
				r.set(r.get() + "x");
				s;
			});
		}
		eq("0x", fl[0]());
		eq("0xx", fl[0]());
		eq("1x", fl[1]());

		// types smaller than a pointer
		var b = false;
		var c:hl.UI8 = 254;
		var f = () -> {
			var r:hl.Ref<Bool> = b;
			r.set(!r.get());
			var r:hl.Ref<hl.UI8> = c;
			r.set(r.get() + 1);
		};
		f();
		t(b);
		eq(255, (c : Int));
	}

	public function testRefTypes() {
		var n:Null<Int> = null;
		var r:hl.Ref<Null<Int>> = n;
		eq(null, r.get());
		r.set(5);
		eq(5, n);

		var i = 10;
		var ri:hl.Ref<Int> = i;
		var r = hl.Ref.make(ri);
		r.get().set(2);
		eq(2, i);
	}

	#if !hl_legacy32
	public function testNumberCompare() {
		var num = new Numbers(); // prevent @:analyzer(ignore)
		var v : hl.I64 = haxe.Int64.make(0xF, 1);
		num.loadInt64(v);
		f(num.i32 == v);
		f(v == num.i32);
		f(num.ui16 == v);
		f(v == num.ui16);
		f(num.ui8 == v);
		f(v == num.ui8);

		var v : Int = 0xF0000001;
		num.loadInt(v);
		t(num.i64 == v);
		t(v == num.i64);
		f(num.ui16 == v);
		f(v == num.ui16);
		f(num.ui8 == v);
		f(v == num.ui8);

		var v : hl.UI16 = 0xF001;
		num.loadUI16(v);
		t(num.i64 == v);
		t(v == num.i64);
		t(num.i32 == v);
		t(v == num.i32);
		f(num.ui8 == v);
		f(v == num.ui8);

		var v : hl.UI8 = 0xF1;
		num.loadUI8(v);
		t(num.i64 == v);
		t(v == num.i64);
		t(num.i32 == v);
		t(v == num.i32);
		t(num.ui16 == v);
		t(v == num.ui16);
	}

	// both conditional jumps target the same merge block, so the JIT selects one incoming value with a CMOV
	static function cmovUI8( a : hl.UI8, b : hl.UI8, c : hl.UI8, x : Int, y : Int ) {
		if( a < b ) {
			x += y;
			if( b < c ) x = 0;
		}
		return x;
	}

	static function cmovUI16( a : hl.UI16, b : hl.UI16, c : hl.UI16, x : Int, y : Int ) {
		if( a < b ) {
			x += y;
			if( b < c ) x = 0;
		}
		return x;
	}

	public function testNumberCompareUnsigned() {
		var a = new Numbers();
		var b = new Numbers();

		// high bit set vs clear: ui8 0x80/0x7F, ui16 0x8080/0x7F7F
		a.loadInt(0x8080);
		b.loadInt(0x7F7F);
		t(a.ui8 > b.ui8);
		t(a.ui8 >= b.ui8);
		f(a.ui8 < b.ui8);
		f(a.ui8 <= b.ui8);
		t(a.ui16 > b.ui16);
		t(a.ui16 >= b.ui16);
		f(a.ui16 < b.ui16);
		f(a.ui16 <= b.ui16);

		// max vs 0
		a.loadInt(0xFFFF);
		b.loadInt(0);
		t(a.ui8 > b.ui8);
		t(b.ui16 < a.ui16);

		t(cmovUI8(0x7F, 0x80, 0xFF, 1, 2) == 0);
		t(cmovUI8(0, 0xFF, 0x80, 1, 2) == 3);
		t(cmovUI16(0x7FFF, 0x8000, 0xFFFF, 1, 2) == 0);
		t(cmovUI16(0, 0xFFFF, 0x8000, 1, 2) == 3);
	}

	public function testGuid() {
		var num = new Numbers(); // prevent @:analyzer(ignore)
		var v : hl.GUID = haxe.Int64.make(0xF, 1);
		num.loadInt64(v);
		t(num.guid == num.i64);
		t(num.guid == v);
		t(v == num.guid);
		t(num.i64 == v);
		t(v == num.i64);
		eq("####-#w##-##&", Std.string(v));
		eq("####-#w##-##&", Std.string(num.guid));
		hl.Api.registerGUIDName(v, "fooF");
		eq("fooF", Std.string(v));
		eq("fooF", Std.string(num.guid));
		hl.Api.registerGUIDName(v, null);
		eq("####-#w##-##&", Std.string(v));
		eq("####-#w##-##&", Std.string(num.guid));

		var v : hl.GUID = haxe.Int64.make(0xF, 1);
		eq("####-#w##-##&", Std.string(v));
		hl.Api.registerGUIDName(v, "fooF");
		eq("fooF", Std.string(v));
		hl.Api.registerGUIDName(v, null);
		eq("####-#w##-##&", Std.string(v));

		var v : hl.GUID = 0xF001;
		eq("####-####-D#&", Std.string(v));

		var v : hl.GUID = -0xF001;
		eq("zzzz-zzzz-kzz", Std.string(v));

		var v : hl.GUID = 0;
		num.loadInt64(v);
		eq("0", Std.string(v));
		eq("0", Std.string(num.guid));

		var v : hl.GUID = 0;
		eq("0", Std.string(v));
	}

	public function testNumbersNull() {
		var num : NumbersNull = {};
		t(cast(num.nui8, hl.UI16) == 0);
		t(cast(num.nui8, Int) == 0);
		t(cast(num.nui8, hl.I64) == 0);
		t(cast(num.nui8, hl.GUID) == 0);

		t(cast(num.nui16, hl.UI8) == 0);
		t(cast(num.nui16, Int) == 0);
		t(cast(num.nui16, hl.I64) == 0);
		t(cast(num.nui16, hl.GUID) == 0);

		t(cast(num.ni32, hl.UI8) == 0);
		t(cast(num.ni32, hl.UI16) == 0);
		t(cast(num.ni32, hl.I64) == 0);
		t(cast(num.ni32, hl.GUID) == 0);

		t(cast(num.ni64, hl.UI8) == 0);
		t(cast(num.ni64, hl.UI16) == 0);
		t(cast(num.ni64, Int) == 0);
		t(cast(num.ni64, hl.GUID) == 0);

		t(cast(num.nguid, hl.UI8) == 0);
		t(cast(num.nguid, hl.UI16) == 0);
		t(cast(num.nguid, Int) == 0);
		t(cast(num.nguid, hl.I64) == 0);

		var v = new Numbers();
		v.loadInt64(0x123456789ABCDEF0i64);
		var num : NumbersNull = {
			nui8 : v.ui8,
			nui16 : v.ui16,
			ni32 : v.i32,
			ni64 : v.i64,
			nguid : v.guid,
		}
		t(num.nui8 == v.ui8);
		t(num.nui16 == v.ui16);
		t(num.ni32 == v.i32);
		t(num.ni64 == v.i64);
		t(num.nguid == v.guid);
	}

	public function testNumberArray() {
		var arr : Array<hl.GUID> = [];
		var i64 : hl.I64 = haxe.Int64.make(1, 1);
		var guid : hl.GUID = haxe.Int64.make(2, -1);
		arr.push(i64);
		arr.push(guid);
		arr.push(10);
		t(arr[0] == i64);
		t(arr[1] == guid);
		t(arr[2] == 10);
		eq("####-#2##-##&", Std.string(arr[0]));
		eq("####-#9zz-zzz", Std.string(arr[1]));
		eq("####-####-##8", Std.string(arr[2]));
		eq("[####-#2##-##&,####-#9zz-zzz,####-####-##8]", Std.string(arr));
		hl.Api.registerGUIDName(guid, "fooF");
		eq("fooF", Std.string(arr[1]));
		eq("[####-#2##-##&,fooF,####-####-##8]", Std.string(arr));
		hl.Api.registerGUIDName(guid, null);
		eq("####-#9zz-zzz", Std.string(arr[1]));
		eq("[####-#2##-##&,####-#9zz-zzz,####-####-##8]", Std.string(arr));
		arr.sort((a, b) -> a > b ? 1 : -1);
		eq("[####-####-##8,####-#2##-##&,####-#9zz-zzz]", Std.string(arr));

		var arr : Array<hl.I64> = [];
		var i64 : hl.I64 = haxe.Int64.make(1, 1);
		var guid : hl.GUID = haxe.Int64.make(2, -1);
		arr.push(i64);
		arr.push(guid);
		arr.push(10);
		t(arr[0] == i64);
		t(arr[1] == guid);
		t(arr[2] == 10);

		var arr : Array<hl.UI16> = [];
		var ui16 : hl.UI16 = 8;
		var i32 : Int = 32;
		var i32big : Int = 0xDEADBEEF;
		arr.push(ui16);
		arr.push(i32);
		arr.push(i32big);
		arr.push(10);
		t(arr[0] == ui16);
		t(arr[1] == i32);
		f(arr[2] == i32big);
		t(arr[2] == 0xBEEF);
		t(arr[3] == 10);

		var arr : Array<hl.UI8> = [];
		var ui8 : hl.UI16 = 0xF7;
		var ui16 : hl.UI16 = 8;
		var i32 : Int = 32;
		var i32big : Int = 0xDEADBEEF;
		arr.push(ui16);
		arr.push(i32);
		arr.push(i32big);
		arr.push(10);
		arr.push(ui8);
		t(arr[0] == ui16);
		t(arr[1] == i32);
		f(arr[2] == i32big);
		t(arr[2] == 0xEF);
		t(arr[3] == 10);
		t(arr[4] == ui8);
	}

	public function testDynamicCallTypes() {
		var guid : hl.GUID = haxe.Int64.make(0xF, 1);
		var other : hl.GUID = haxe.Int64.make(2, 3);
		var c = new DynCalls();
		var d : Dynamic = c;

		Reflect.setProperty(c, "guid", guid);
		t(c.guid == guid);
		var r : hl.GUID = d.retGuid(guid, 1, other);
		t(r == guid);
		var r : hl.GUID = d.retGuid(guid, 0, other);
		t(r == other);

		Reflect.setProperty(c, "struct", new DynStruct(5));
		eq(5, c.struct.value);
		var r : DynStruct = Reflect.callMethod(c, c.retStruct, [new DynStruct(6)]);
		eq(6, r.value);
		var h = new DynStructHolder();
		h.s.value = 7;
		var r : DynStruct = Reflect.callMethod(c, c.retPacked, [h]);
		eq(7, r.value);

		t(d.nulls(1, null, 2.5));

		// closure wrappers
		var fun : Dynamic = function( v : hl.GUID ) return v == guid;
		var isGuid : Dynamic -> Bool = fun;
		t(isGuid(guid));
		f(isGuid(other));
		var fun : Dynamic = function( v : Dynamic ) return Std.string(v);
		var toStr : hl.GUID -> String = fun;
		eq("####-#w##-##&", toStr(guid));
	}

	public function testNumberOp() {
		var a = new Numbers();
		a.loadInt64(0x123456789ABCDEF0i64);
		var b = new Numbers();
		b.loadInt64(0xF0123456789ABCDEi64);

		t(a.ui8 + b.ui8 == (206 : hl.UI8));
		t(a.ui8 + b.ui8 == 206);
		t(a.ui8 - b.ui8 == 18);
		t(a.ui8 * b.ui8 == 32);
		t(a.ui8 << 1 == 480); // Int
		t(a.ui8 >> 1 == 120);
		t(a.ui8 % b.ui8 == 18);
		t(a.ui8 & b.ui8 == 208);
		t(a.ui8 | b.ui8 == 254);
		t(a.ui8 ^ b.ui8 == 46);

		t(a.ui16 + b.ui16 == (39886 : hl.UI16));
		t(a.ui16 + b.ui16 == 39886);
		t(a.ui16 - b.ui16 == 8722);
		t(a.ui16 * b.ui16 == 37920);
		t(a.ui16 << 1 == 114144); // Int
		t(a.ui16 >> 1 == 28536);
		t(a.ui16 % b.ui16 == 8722);
		t(a.ui16 & b.ui16 == 40144);
		t(a.ui16 | b.ui16 == 65278);
		t(a.ui16 ^ b.ui16 == 25134);

		t(a.ui8 + a.ui16 == 57312);
		t(a.ui16 + a.ui8 == 57312);
		t(a.ui8 + a.i32 == 224); // UI8
		t(a.i32 + a.ui8 == 224);
		t(a.ui16 + a.i32 == 48608); // UI16
		t(a.i32 + a.ui16 == 48608);

		t(a.i64 + b.i64 == 163971058432973774i64);
		t(a.i64 - b.i64 == 2459565876494606866i64);
		t(a.i64 * b.i64 == -3777164426036014048i64);
		t(a.i64 << 1 == a.i64 * 2i64);
		t(a.i64 >> 1 == a.i64 / 2i64);
		t(a.i64 / b.i64 == -1i64); // hl.I64.div return I64
		t(a.i64 % b.i64 == a.i64 + b.i64);
		t(a.i64 & b.i64 == b.i64 & a.i64);
		t(a.i64 | b.i64 == -993476380043837698i64);
		t(a.i64 | b.i64 == b.i64 | a.i64);
		t(a.i64 ^ b.i64 == -2150923818520649170i64);
		t(a.i64 ^ b.i64 == b.i64 ^ a.i64);
	}

	private function numberFun( v : Numbers, ui8 : hl.UI8, ui16 : hl.UI16, i32 : Int, i64: hl.I64, guid : hl.GUID ) {
		t(v.ui8 == ui8);
		t(v.ui16 == ui16);
		t(v.i32 == i32);
		t(v.i64 == i64);
		t(v.guid == guid);
	}

	private function numberFunOpt( ?v : Numbers, ?ui8 : hl.UI8, ?ui16 : hl.UI16, ?i32 : Int, ?i64: hl.I64, ?guid : hl.GUID ) {
		t(v?.ui8 == ui8);
		t(v?.ui16 == ui16);
		t(v?.i32 == i32);
		t(v?.i64 == i64);
		t(v?.guid == guid);
	}

	private function numberFunDefault( v : Numbers, ui8 : hl.UI8 = 1, ui16 : hl.UI16 = 1, i32 : Int = 1, i64: hl.I64 = 1, guid : hl.GUID = 1 ) {
		t(v.ui8 == ui8);
		t(v.ui16 == ui16);
		t(v.i32 == i32);
		t(v.i64 == i64);
		t(v.guid == guid);
	}

	public function testNumberCall() {
		var v = new Numbers();
		v.loadInt64(0x123456789ABCDEF0i64);
		numberFun(v, v.ui8, v.ui16, v.i32, v.i64, v.guid);
		numberFunOpt(v, v.ui8, v.ui16, v.i32, v.i64, v.guid);
		numberFunOpt();
		var v = new Numbers();
		v.loadInt(1);
		numberFunDefault(v);
	}
	#end
}
