class Main {
	@:hlNative("std", "ptr_compare")
	@:hlNoStore(a, c)
	static function compare(a:Dynamic, b:Dynamic):Int
		return 0;

	static function main() {
		compare(null, null);
	}
}
