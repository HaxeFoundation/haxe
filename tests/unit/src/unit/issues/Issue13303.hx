package unit.issues;

import utest.Assert;

class Issue13303 extends Test {
	var log:Array<String>;
	var obj:Obj;

	function setup() {
		log = [];
		obj = new Obj();
	}

	function testArrayIndex() {
		var a:Array<Num> = [1, 10];
		eq(2, a[index(0)].twice());
		same([2, 10], a);
		Assert.same(["index 0"], log);

		var a:Array<Num> = [1, 10];
		var i = 0;
		eq(2, a[i++].twice());
		eq(1, i);
		same([2, 10], a);
	}

	function testField() {
		eq(10, getObj().num.twice());
		eq(10, obj.num.toInt());
		Assert.same(["getObj"], log);
	}

	function testNested() {
		eq(20, getObj().array[index(1)].twice());
		same([1, 20], obj.array);
		Assert.same(["getObj", "index 1"], log);
	}

	function testEvaluationOrder() {
		eq(13, getObj().array[index(1)].add(index(3)));
		Assert.same(["getObj", "index 1", "index 3"], log);
	}

	function testArgumentModifiesReceiver() {
		var a:Array<Num> = [1, 10];
		var i = 0;
		eq(1, a[i].add(i++));
		same([1, 10], a);

		var a:Array<Num> = [1, 10];
		var old = a;
		eq(4, a[0].add({
			a = [100];
			3;
		}));
		same([4, 10], old);
		same([100], a);
	}

	function testVoid() {
		var a:Array<Num> = [1, 10];
		a[index(1)].addVoid(4);
		same([1, 14], a);
		Assert.same(["index 1"], log);
	}

	function index(i:Int) {
		log.push('index $i');
		return i;
	}

	function getObj() {
		log.push("getObj");
		return obj;
	}

	function same(expected:Array<Int>, actual:Array<Num>, ?p:haxe.PosInfos) {
		Assert.same(expected, [for (n in actual) n.toInt()], p);
	}
}

private class Obj {
	public var num:Num = 5;
	public var array:Array<Num> = [1, 10];

	public function new() {}
}

private abstract Num(Int) from Int {
	public inline function twice():Int {
		this *= 2;
		return this;
	}

	public inline function add(n:Int):Int {
		this += n;
		return this;
	}

	public inline function addVoid(n:Int):Void {
		this += n;
	}

	public inline function toInt():Int {
		return this;
	}
}
