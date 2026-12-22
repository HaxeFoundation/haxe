package unit.issues;

class Issue13276 extends unit.Test {
	function testSplit() {
		aeq(["Pascal", "Case"], ~/(?<=[a-z])(?=[A-Z])/g.split("PascalCase"));
		aeq(["a", "Bc", "D"], ~/(?=[A-Z])/g.split("aBcD"));
		aeq(["", "a", "b", "c", ""], ~//g.split("abc"));
		aeq(["a", "B", "c", "D"], ~/(?=[A-Z])|,/g.split("aB,cD"));
	}

	function testReplace() {
		eq("Pascal_Case", ~/(?<=[a-z])(?=[A-Z])/g.replace("PascalCase", "_"));
		eq("a_Bc_D", ~/(?=[A-Z])/g.replace("aBcD", "_"));
		eq("a_B_c_D", ~/(?=[A-Z])|,/g.replace("aB,cD", "_"));
		eq("|ab| |cd|", ~/\b/g.replace("ab cd", "|"));
	}
}
