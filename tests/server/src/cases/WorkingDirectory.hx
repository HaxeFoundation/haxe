package cases;

class WorkingDirectory extends TestCase {
	/* the same arguments from another directory: the class paths are not the same ones */
	function testRelativeClassPath() {
		var args = ["-main", "Main", "--interp"];
		for (dir in ["a", "b"]) {
			vfs.putContent('$dir/Main.hx', 'class Main { static function main() Sys.println("in $dir"); }');
		}
		for (dir in ["a", "b"]) {
			runHaxeJson([], ServerMethods.SetCwd, {dir: haxe.io.Path.join([TestCase.rootCwd, testDir, dir])});
			runHaxe(args);
			assertHasPrint("in " + dir);
			runHaxe(args);
			assertHasPrint("in " + dir);
			assertReuse("Main");
		}
	}
}
