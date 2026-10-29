package unit.issues;

import haxe.macro.Context;
import haxe.macro.Expr;
import utest.Assert;

@:structInit
private class Student {
	public final name:String;
	public final score:Int;
}

private abstract A(String) {
	public function new() {
		this = "";
	}

	@:arrayAccess public function arrayWrite(k:String, v:Array<Dynamic>) {}
}

private abstract MultiSetter(Array<String>) {
	public function new() {
		this = [];
	}

	@:arrayAccess public function setInt(k:String, v:Int):Int {
		this.push('$k:int:$v');
		return v;
	}

	@:arrayAccess public function setString(k:String, v:String):String {
		this.push('$k:str:$v');
		return v;
	}

	public function toString():String {
		return this.join(",");
	}
}

@:functionalInterface
private interface Mapper<T> {
	function apply(value:T):T;
}

private abstract GenericSetter(Int) from Int {
	@:arrayAccess function set<K:V, V>(key:K, value:V):V
		return value;

	@:arrayAccess function setMapper<T>(key:Mapper<T>, value:String):String
		return value;
}

private abstract FailKey(String) {
	@:from static macro function fromInt(e:ExprOf<Int>):ExprOf<FailKey> {
		Context.error("Unreached setter macro was executed!", e.pos);
		return macro cast "";
	}
}

private abstract MultiMacro(Array<String>) {
	public function new() {
		this = [];
	}

	@:arrayAccess public function setInt(k:Int, v:Int):Int {
		this.push('int:$k=$v');
		return v;
	}

	@:arrayAccess public function setMacro(k:FailKey, v:String):String {
		this.push('macro:$k=$v');
		return v;
	}

	public function toString():String {
		return this.join(",");
	}
}

private abstract MonoKeyPolluteWrite(Array<String>) {
	public function new() {
		this = [];
	}

	@:arrayAccess public function set1<T>(k:Array<T>, v:T):T {
		this.push('set1:${k.length}=$v');
		return v;
	}

	@:arrayAccess public function set2(k:Array<String>, v:Int):Int {
		this.push('set2:${k.length}=$v');
		return v;
	}

	public function toString():String {
		return this.join(",");
	}
}

private abstract Same<T>(Array<T>) {
	public function new() {
		this = [];
	}

	@:arrayAccess public function set(k:T, v:T):T {
		this.push(k);
		this.push(v);
		return v;
	}

	public function getAll():Array<T> {
		return this;
	}
}

private abstract TypedKey<T>(String) {
	public function new(s:String) {
		this = s;
	}
}

private abstract TypedStore(Array<Dynamic>) {
	public function new() {
		this = [];
	}

	@:arrayAccess public function set<T>(k:TypedKey<T>, v:T):T {
		this.push(v);
		return v;
	}

	public function getLast():Dynamic {
		return this[this.length - 1];
	}
}

private abstract ConstrainedKey(Array<String>) {
	public function new() {
		this = [];
	}

	@:arrayAccess public function setFloat<T:Float>(k:T, v:Student):Student {
		this.push('float:${v.name}');
		return v;
	}

	@:arrayAccess public function setString(k:String, v:Student):Student {
		this.push('str:${v.name}');
		return v;
	}

	public function toString():String {
		return this.join(",");
	}
}

class Issue10655 extends Test {
	function test() {
		var map = new Map<String, Student>();

		var student1:Student = {name: "Boris", score: 20};
		map["the best"] = student1;

		map["the worst"] = {name: "Vianney", score: -1};
		Assert.pass();
	}

	function test2() {
		var a = new A();
		a["foo"] = [1, "foo"];
		Assert.pass();
	}

	function testMultiSetter() {
		var m = new MultiSetter();
		m["a"] = 42;
		m["b"] = "hello";
		eq("a:int:42,b:str:hello", m.toString());
	}

	function testGenericSetter() {
		var g:GenericSetter = 0;
		var result = g[{a: 1, b: 2}] = {a: 3};
		eq(3, result.a);
		var id = x -> x;
		eq(1, (g[id] = id)(1));
	}

	function testUnreachedMacroKey() {
		var m = new MultiMacro();
		m[1] = 42;
		eq("int:1=42", m.toString());
	}

	function testMonoKeyPollute() {
		var mp = new MonoKeyPolluteWrite();
		var arr = [];
		mp[arr] = 42;
		arr.push(1);
		eq(1, arr[0]);
		eq("set1:0=42", mp.toString());
	}

	function testAbstractParamInferredFromKey() {
		var s = new Same();
		var student1:Student = {name: "Boris", score: 20};
		s[student1] = {name: "Vianney", score: -1};
		eq("Vianney", s.getAll()[1].name);
	}

	function testMethodParamInferredFromKey() {
		var store = new TypedStore();
		var key = new TypedKey<Student>("s");
		store[key] = {name: "Vianney", score: -1};
		var s:Student = store.getLast();
		eq("Vianney", s.name);
	}

	function testConstrainedKeyOverload() {
		var c = new ConstrainedKey();
		c["k"] = {name: "Vianney", score: -1};
		c[1.5] = {name: "Boris", score: 20};
		eq("str:Vianney,float:Boris", c.toString());
	}
}
