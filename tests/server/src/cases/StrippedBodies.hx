package cases;

import haxe.display.Display;
import haxe.display.FsPath;
import haxe.display.Server;
import utest.Assert;

using StringTools;

/**
	Between two requests, the server takes the function bodies out of the parsed files whose
	module is typed, and keeps them serialized, to save memory. They are put back when the
	file is typed again. What a build, the references and the symbols of a file give must
	not change.
**/
class StrippedBodies extends TestCase {
	static final MAIN = "class Main {
	static function main() {
		var local = Dep.value();
		Sys.println(local + 1);
	}
}";

	static final DEP = "class Dep {
	public static function value():Int {
		return 1;
	}
}";

	static final DEP_CHANGED = "class Dep {
	public static function value():Int {
		return 41;
	}
}";

	static final ARGS = ["--main", "Main", "--interp"];

	// Main is typed again because Dep changed: its bodies are put back
	function testBuildAfterADependencyChanged(_) {
		vfs.putContent("Main.hx", MAIN);
		vfs.putContent("Dep.hx", DEP);
		runHaxe(ARGS);
		assertHasPrint("2");
		// (a request in between, so the bodies of Main are taken out after the build)
		runHaxeJson(ARGS, DisplayMethods.Hover, {file: new FsPath("Dep.hx"), offset: DEP.indexOf("value")});
		vfs.putContent("Dep.hx", DEP_CHANGED);
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Dep.hx")});
		runHaxe(ARGS);
		assertHasPrint("42");
		Assert.isTrue(hasMessage("Main.hx (cached, function bodies put back)"));
	}

	// a use of Dep.value in the body of Main, after its bodies were taken out
	function testReferencesInATakenOutBody(_) {
		vfs.putContent("Main.hx", MAIN);
		vfs.putContent("Dep.hx", DEP);
		runHaxe(ARGS);
		runHaxeJson(ARGS, DisplayMethods.Hover, {file: new FsPath("Dep.hx"), offset: DEP.indexOf("value")});
		runHaxeJson(ARGS, DisplayMethods.FindReferences, {
			file: new FsPath("Dep.hx"),
			kind: WithBaseAndDescendants,
			offset: DEP.indexOf("value")
		});
		var files = parseGotoDefinitionLocations().map(l -> haxe.io.Path.withoutDirectory(l.file.toString()));
		Assert.same(["Main.hx"], files);
	}

	// the symbols of a file list its local variables, which are in its bodies
	function testSymbolsOfATakenOutFile(_) {
		vfs.putContent("Main.hx", MAIN);
		vfs.putContent("Dep.hx", DEP);
		runHaxe(ARGS);
		runHaxeJson(ARGS, DisplayMethods.Hover, {file: new FsPath("Dep.hx"), offset: DEP.indexOf("value")});
		runHaxe(ARGS.concat(["--display", "Main.hx@0@module-symbols"]));
		Assert.isTrue(lastResult.stderr.contains('"name":"local"'));
	}
}
