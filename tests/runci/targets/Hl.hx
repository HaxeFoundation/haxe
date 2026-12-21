package runci.targets;

import sys.FileSystem;
import runci.System.*;
import runci.Config.*;

using StringTools;
using haxe.io.Path;

class Hl {
	static final hlSrc = Path.join([getDownloadPath(), "hashlink"]);

	static final hlBuild = Path.join([getDownloadPath(), "hashlink_build"]);

	static var hlBinary = if (!commandSucceed("hl", ["--version"])) {
			Path.join([getInstallPath(), "hashlink", systemName == 'Windows' ? '' : 'bin', "hl" + ((systemName == "Windows") ? ".exe" : "")]);
		} else {
			commandResult(if (systemName == "Windows") "where" else "which", ["hl"]).stdout.trim();
		};

	static var hlInstallBinDir = hlBinary.directory();
	static var hlInstallDir = if (systemName == "Windows") hlInstallBinDir else hlInstallBinDir.directory();
	static var hlInstallLibDir = if (systemName == "Windows") hlInstallDir else Path.join([hlInstallDir, "lib"]);

	static var withJitTests = true;
	static var withHlcTests = true;

	static var msbuildPlatform:String = 'x64';

	static var hlRelease:Null<String> = null;

	static function installHlRelease() {
		final platformName = switch (systemName) {
			case "Linux" if (arch == Amd64): "linux-amd64";
			case "Mac" if (arch == Amd64): "darwin";
			case "Windows": "win";
			case _: null;
		}
		if (platformName == null)
			throw '--hl-release is only supported on x86_64 Linux, Mac and Windows';

		final installDir = Path.join([getInstallPath(), 'hashlink-$hlRelease']);
		hlInstallBinDir = hlInstallDir = hlInstallLibDir = installDir;
		hlBinary = Path.join([installDir, "hl" + (systemName == "Windows" ? ".exe" : "")]);
		switch (systemName) {
			case "Linux": Sys.putEnv("LD_LIBRARY_PATH", installDir + ":" + (Sys.getEnv("LD_LIBRARY_PATH") ?? ""));
			case "Mac": Sys.putEnv("DYLD_LIBRARY_PATH", installDir + ":" + (Sys.getEnv("DYLD_LIBRARY_PATH") ?? ""));
			case _:
		}
		addToPATH(installDir);

		if (FileSystem.exists(hlBinary)) {
			infoMsg('hl $hlRelease has already been installed at $hlBinary.');
		} else {
			final archiveName = 'hashlink-$hlRelease.0-$platformName' + (systemName == "Windows" ? ".zip" : ".tar.gz");
			final archive = Path.join([getDownloadPath(), archiveName]);
			FileSystem.createDirectory(getDownloadPath());
			runNetworkCommand("curl", ["-fsSL", 'https://github.com/HaxeFoundation/hashlink/releases/download/$hlRelease/$archiveName', "-o", archive]);
			FileSystem.createDirectory(installDir);
			runCommand("tar", ["-xf", archive, "-C", installDir, "--strip-components=1"]);
		}
		runCommand(hlBinary, ["--version"]);
	}

	static function getHlSrc() {
		if (!FileSystem.exists(hlSrc))
			runCommand("git", ["clone", "--depth=1", "https://github.com/HaxeFoundation/hashlink.git", hlSrc]);
		else
			infoMsg("Reusing hashlink repository");
	}

	static public function getHlDependencies() {
		if (hlRelease != null)
			installHlRelease();

		Sys.putEnv("HASHLINK", hlInstallDir);
		if (systemName == "Windows") {
			Sys.putEnv("HASHLINK_SRC", hlInstallDir);
			Sys.putEnv("HASHLINK_BIN", hlInstallBinDir);
		}

		if (hlRelease != null) {
			// hlc uses the latest hashlink haxelib
			getHlSrc();
			haxelibDev("hashlink", '$hlSrc/other/haxelib/');
			return;
		}

		if (FileSystem.exists(hlBinary)) {
			infoMsg('hl has already been installed at $hlBinary.');
			return;
		}
		getHlSrc();

		switch (systemName) {
			case "Linux":
				Linux.requireAptPackages(["libpng-dev", "libjpeg-turbo8-dev", "libturbojpeg", "zlib1g-dev", "libvorbis-dev", "libsqlite3-dev"]);
			case "Mac":
			case "Windows":
				//pass
		}

		FileSystem.createDirectory(hlBuild);
		final args = systemName == "Windows" ? ["-DCMAKE_SYSTEM_VERSION=10.0.19041.0"] : ["-GNinja"];
		if (systemName == "Mac") {
			args.push("-DDOWNLOAD_DEPENDENCIES=ON");
		}
		runCommand("cmake", args.concat([
			"-DBUILD_TESTING=OFF",
			"-DWITH_DIRECTX=OFF",
			"-DWITH_FMT=ON",
			"-DWITH_OPENAL=OFF",
			"-DWITH_SDL=OFF",
			"-DWITH_SQLITE=ON",
			"-DWITH_SSL=ON",
			"-DWITH_UI=OFF",
			"-DWITH_UV=OFF",
			"-DWITH_VIDEO=OFF",
			"-DCMAKE_INSTALL_PREFIX=" + hlInstallDir,
			"-B" + hlBuild,
			"-H" + hlSrc
		]));
		runCommand("cmake", [
			"--build", hlBuild
		]);
		runCommand("cmake", ["--build", hlBuild, "--target", "install"]);

		addToPATH(hlInstallBinDir);
		if (withJitTests) {
			runCommand(hlBinary, ["--version"]);
		}

		haxelibDev("hashlink", '$hlSrc/other/haxelib/');
	}

	static function buildAndRunHlc(dir:String, filename:String, ?run) {
		if (run == null) run = runCommand;

		final compiler = if (systemName == "Mac") "clang" else "gcc";
		final extraCompilerFlags = switch (systemName) {
			case "Windows": ["-ldbghelp", "-municode"];
			case "Mac": ["-rpath", hlInstallLibDir];
			case _: ['-Wl,-rpath,$hlInstallLibDir'];
		};

		runCommand(compiler, [
			"-o", '$dir/$filename.exe',
			'$dir/$filename.c',
			'-I$dir',
			'-I$hlInstallDir/include',
			'-L$hlInstallLibDir',
			'$hlInstallLibDir/fmt.hdll',
			'$hlInstallLibDir/ssl.hdll',
			'$hlInstallLibDir/sqlite.hdll',
			"-lm",
			"-lhl"
		].concat(extraCompilerFlags));

		run('$dir/$filename.exe', []);

		// Run with MSBuild
		if (systemName == "Windows") {
			runCommand("MSBuild.exe", [
				'$dir/$filename.sln',
				'-nologo', '-verbosity:minimal',
				'-t:$filename:Rebuild',
				'-property:Configuration=Release',
				'-property:Platform=$msbuildPlatform'
			]);
			run('$dir${msbuildPlatform == 'x64' ? '/x64' : ''}/Release/$filename.exe', []);
		}
	}

	static function buildAndRun(hxml:String, target:String, ?args:Array<String>) {
		if (args == null) args = [];

		if (withJitTests) {
			runCommand("haxe", [hxml, "-hl", '$target/hl-jit.hl'].concat(args));
			runCommand(hlBinary, ['$target/hl-jit.hl']);
		}

		if (withHlcTests) {
			runCommand("haxe", [hxml, "-hl", '$target/hlc.c', "-D", "hlgen.makefile=ci"].concat(args));
			buildAndRunHlc(target, "hlc");
		}
	}

	static public function run(testArgs:Array<String>, haxeArgs:Array<String>) {
		final msbuildPlatformArgIndex = testArgs.lastIndexOf("--msbuild-platform");
		if (msbuildPlatformArgIndex != -1) {
			msbuildPlatform = testArgs[msbuildPlatformArgIndex + 1] ?? throw "--msbuild-platform needs an argument";
			testArgs.splice(msbuildPlatformArgIndex, 2);
		}
		withJitTests = !testArgs.remove("--skip-hl-jit");
		withHlcTests = !testArgs.remove("--skip-hlc");
		final hlReleaseArgIndex = testArgs.lastIndexOf("--hl-release");
		if (hlReleaseArgIndex != -1) {
			hlRelease = testArgs[hlReleaseArgIndex + 1] ?? throw "--hl-release needs an argument";
			testArgs.splice(hlReleaseArgIndex, 2);
		}

		haxeArgs = haxeArgs.concat(testArgs);

		getHlDependencies();

		final hlVerArgs = ["-D", 'hl-ver=${hlRelease ?? "2.0"}.0'];
		final extraArgsList = if (hlRelease != null) [hlVerArgs] else [
			for (analyzerArgs in [[], ["--undefine", "analyzer-optimize"]])
				for (versionArgs in [["-D", "hl-ver=1.16.0"], ["-D", "hl-ver=1.16.0", "-D", "hl_legacy32"], ["-D", "hl-ver=2.0.0"]])
					analyzerArgs.concat(versionArgs)
		];
		for (extraArgs in extraArgsList) {
			if (Hl.withJitTests) {
				runCommand("haxe", ["compile-hl.hxml"].concat(extraArgs).concat(haxeArgs));
				runCommand(hlBinary, ['bin/unit.hl']);
			}
			if (Hl.withHlcTests) {
				runCommand("haxe", ["compile-hlc.hxml"].concat(extraArgs).concat(haxeArgs));
				buildAndRunHlc("bin/hlc", "unit", runCommand);
			}
		}

		changeDirectory(threadsDir);
		buildAndRun("build.hxml", "export/threads", hlVerArgs);

		changeDirectory(sysDir);
		if (Hl.withJitTests) {
			runCommand("haxe", haxeArgs.concat(["compile-hl.hxml"]));
			runSysTest(hlBinary, ["bin/hl/sys.hl"]);
		}
		if (Hl.withHlcTests) {
			runCommand("haxe", haxeArgs.concat(["compile-hlc.hxml"]));
			function dontRun(cmd,?args) {}
			buildAndRunHlc("bin/hlc/testArguments", "TestArguments", dontRun);
			buildAndRunHlc("bin/hlc/exitCode", "ExitCode", dontRun);
			buildAndRunHlc("bin/hlc/utilityProcess", "UtilityProcess", dontRun);
			buildAndRunHlc("bin/hlc/sys", "sys", (cmd, ?args) -> runSysTest(FileSystem.fullPath(cmd), args));
		}

		changeDirectory(getMiscSubDir("cross", "eventLoop"));
		buildAndRun("build-hl.hxml", "bin/eventLoop");

		// these are generic tests for genhl which shouldn't actually execute the .hl using hl jit,
		// so they are not skipped with --skip-hl-jit
		changeDirectory(hlcodeDir);
		runCommand("haxe", ["compile.hxml"]);

		changeDirectory(getMiscSubDir(""));
		runCommand("haxe", ["run-base.hxml", "--run", "Main", "hl"]);

		if (Hl.withHlcTests) {
			final hlcTemplateDefine = systemName == "Windows" ? "hlgen.makefile=vs2026" : "hlgen.makefile=make";
			runCommand("haxe", ["run-base.hxml", "--run", "Main", "hlc", "-D", hlcTemplateDefine].concat(haxeArgs));
		}
	}
}
