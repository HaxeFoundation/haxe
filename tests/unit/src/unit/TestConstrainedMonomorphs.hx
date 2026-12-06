package unit;

import utest.Assert;

private typedef IdentityOf<T> = T;

private class MyNotString {
	var s:String;

	public function new(s:String) {
		this.s = s;
	}

	public function toUpperCase() {
		return new MyNotString(s.toUpperCase());
	}

	public function getString() {
		return s;
	}
}

#if jvm
@:native("unit.DetectiveHaxeExtern")
extern private class DetectiveHaxeExtern {
	overload static function itWasYou(i1:Int, i2:Int):String;
	overload static function itWasYou(s1:String, s2:String):String;
	overload static function itWasYou(f1:Float, f2:Float):String;
}

@:native("unit.DetectiveHaxeExtern")
@:keep
private class DetectiveHaxeImplementation {
	overload static function itWasYou(s1:String, s2:String) {
		return s1 + s2;
	}
}
#end

#if neko
@:native("unit.Issue6065Extern")
extern class Issue6065Extern {
    @:overload(function(t:String):String {})
    static function f<T:Int>(t:T):T;
}

@:native("unit.Issue6065Extern")
@:keep
class Issue6065Implementation {
    static public function f<T>(t:T) {
		return t;
	}
}
#end

private abstract ScoreLookup(Int) {
	public function new() {
		this = 0;
	}

	@:arrayAccess public function getNumeric<T:Float>(q:{values:Array<T>, target:T}):String {
		return "numeric";
	}

	@:arrayAccess public function getByLabel<T>(q:{values:Array<T>, target:String}):String {
		return "label";
	}
}

private abstract ListAppender(Int) {
	public function new() {
		this = 0;
	}

	@:arrayAccess public function appendString(list:Array<String>, value:String):String {
		list.push(value);
		return value;
	}

	@:arrayAccess public function appendValue<T>(list:Array<T>, value:T):T {
		list.push(value);
		return value;
	}
}

private abstract TileGrid(Array<Array<String>>) from Array<Array<String>> {
	@:arrayAccess public function setRegion(region:{x:Int, y:Int, ?width:Int}, tiles:Array<String>):Void {
		throw "Expected a single tile";
	}

	@:arrayAccess public function setCell(cell:{x:Int, y:Int}, tile:String):Void {
		this[cell.y][cell.x] = tile;
	}
}

class TestConstrainedMonomorphs extends Test {

	function infer(arg) {
		var s1:MyNotString = arg.toUpperCase();
		var s:MyNotString = arg;
		HelperMacros.typedAs(arg, (null : MyNotString));
		return s.getString() + s1.getString();
	}

	function testNarrowingInference() {
		eq("fooFOO", infer(new MyNotString("foo")));
	}

	#if jvm
	function testDetectiveHaxe() {
		var a = null;
		eq("nullfoo", DetectiveHaxeExtern.itWasYou(a, "foo"));
	}

	function testDetectiveHaxe2() {
		var a = [];
		eq("nullfoo", DetectiveHaxeExtern.itWasYou(a[0], "foo"));
	}

	#if maybe_todo
	function testDetectiveHaxe3() {
		/* This doesn't work because the monomorphs of the inner function are not in-context while
		   the call is being made. */
		var a = () -> null;
		eq("nullfoo", DetectiveHaxeExtern.itWasYou(a(), "foo"));
	}

	static var a = null;
	function testDetectiveHaxe4() {
		/* Similar problem: The monomorph of `static var a` is not in-context,  so it's not reset after the
		   call failed. */
		eq("nullfoo", DetectiveHaxeExtern.itWasYou(a, "foo"));
	}
	#end

	#end

	static function merge<A:{}, B:{}, C:A & B>(a:A, b:B):C {
		return cast {
			foo: (cast a).foo,
			bar: (cast b).bar
		};
	}

	function testMergedConstraints() {
		var a = merge({foo: 5}, {bar: "bar"});
		eq(5, a.foo);
		eq("bar", a.bar);
		t(HelperMacros.typeError(a.oh));
	}

	public static function returnC<C:{foo:Int}>():C {
		return notMerge();
	}

	public static function notMerge<C:{foo:Int}>():C {
		return null;
	}

	#if neko
	public function testIssue6065() {
		eq("hi", Issue6065Extern.f("hi"));
	}
	#end

	static function constrainedToSibling<A:B, B>(a:A, b:B):Void {}

	function testUnifyMonoWithItsConstraintTarget() {
		// unifying A with B replays A's mono-mono constraint onto B itself;
		// the resulting self-edge sent classify_down_constraints into
		// unbounded recursion (compiler hang)
		var x = null;
		constrainedToSibling(x, x);
		noAssert();
	}

	static function constrainedToNullOfSibling<A:Null<B>, B>(a:A, b:B):Void {}

	static function constrainedToTypedefOfSibling<A:IdentityOf<B>, B>(a:A, b:B):Void {}

	function testUnifyMonoWithFollowTransparentConstraintTarget() {
		// Null<B> and typedefs follow to the bare monomorph, creating the same
		// mono-mono constraint edge as a direct A:B constraint
		var x = null;
		constrainedToNullOfSibling(x, x);
		var y = null;
		constrainedToTypedefOfSibling(y, y);
		noAssert();
	}

	function testArrayAccessMonoRollbackRead() {
		var lookup = new ScoreLookup();
		var nums = [];
		eq("label", lookup[{values: nums, target: "avg"}]);
		nums.push(1);
		eq(1, nums[0]);

		var nums2 = new Array();
		eq("label", lookup[{values: nums2, target: "avg"}]);
		nums2.push(2);
		eq(2, nums2[0]);
	}

	function testArrayAccessMonoRollbackWrite() {
		var appender = new ListAppender();
		var items = new Array();
		appender[items] = 42;
		items.push(1);
		eq(42, items[0]);
		eq(1, items[1]);
	}

	function testRejectedRegionSetterKeepsCellType() {
		var rows = [["sand"]];
		var grid:TileGrid = rows;
		var cell = {x: 0, y: 0};
		grid[cell] = "grass";
		eq("grass", rows[0][0]);
		t(HelperMacros.typeError(cell.width));
	}

}
