package unit.hxcpp_issues;

private interface Interface {}

class Issue751 extends Test {
	function test() {
		final s:std.String = "";

		f(s is Interface);

		exc(() -> {
			cast(s, Interface);
		});
	}
}
