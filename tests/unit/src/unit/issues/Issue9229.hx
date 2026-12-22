package unit.issues;

private class Parent {
	public var x:Int = 0;

	public function new() {}

	public function setX(n:Int) {
		return x = n * 80;
	}

	public function add(a:Int, b:Int) {
		return a + b;
	}
}

private class Child extends Parent {
	override function setX(n:Int) {
		return x = super.setX(n) + 999;
	}

	override function add(a:Int, b:Int) {
		var values = [x = super.add(a, b), x = super.add(x, b)];
		return values[0] * 10 + values[1];
	}
}

private class GrandChild extends Child {
	override function setX(n:Int) {
		return x = super.setX(n) + 1;
	}
}

class Issue9229 extends Test {
	function test() {
		var child = new Child();
		eq(1799, child.setX(10));
		eq(1799, child.x);
		eq(35, child.add(1, 2));
		eq(5, child.x);
	}

	function testGrandChild() {
		var child = new GrandChild();
		eq(1800, child.setX(10));
		eq(1800, child.x);
	}
}
