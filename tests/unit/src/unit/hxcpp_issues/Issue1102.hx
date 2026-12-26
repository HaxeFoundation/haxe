package unit.hxcpp_issues;

import utest.Assert;

#if (cpp && !cppia)
@:generic
private class Reflective<T> {
	public final field:Int = 42;
	public function new() {}
}

@:generic
@:unreflective
private class Unreflective<T> {
	public final field:Int = 42;
	public function new() {}
}
#end

class Issue1102 extends Test {
	#if (cpp && !cppia)
	function test() {
		final reflective = new Reflective<Int>();
		eq(42, reflective.field);
		Assert.notNull(Reflect.field(reflective, "field"));

		final unreflective = new Unreflective<Int>();
		eq(42, unreflective.field);
		Assert.isNull(Reflect.field(unreflective, "field"));
	}
	#end
}
