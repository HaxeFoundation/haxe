package unit.issues;

import utest.Assert;

class Issue13300 extends Test {
	function testShift() {
		var a:Array<Null<Int>> = [5, 6, 7];
		a.shift();
		a.shift();
		a.resize(3);
		Assert.same([7, null, null], a);
	}

	function testRemove() {
		var a:Array<Null<Int>> = [5, 6, 7];
		a.remove(5);
		a.remove(6);
		a.resize(3);
		Assert.same([7, null, null], a);
	}

	function testSplice() {
		var a:Array<Null<Int>> = [5, 6, 7];
		a.splice(0, 2);
		a.resize(3);
		Assert.same([7, null, null], a);
	}

	function testSet() {
		var a:Array<Null<Int>> = [5, 6, 7];
		a.splice(0, 2);
		a[2] = 9;
		Assert.same([7, null, 9], a);
	}
}
