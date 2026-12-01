class Main {
	static function main() {
		var file = "out/hlcode.txt";
		if (!sys.FileSystem.exists(file))
			throw '$file not found';
		// removed so that the next run checks a fresh dump
		sys.FileSystem.deleteFile(file);
	}
}
