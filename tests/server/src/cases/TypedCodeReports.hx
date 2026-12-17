package cases;

import haxe.display.FsPath;
import haxe.display.Protocol;
import utest.Assert;

/**
	Semantic tokens and inlay hints tell the calls of a file as they are written, never inlined. The macros
	that run while the file is typed still inline theirs: an inline function has no body of its own to call
	in the interpreter.
**/
class TypedCodeReports extends TestCase {
	static final MAIN = "enum Color { Red; Green(v:Int); }
class Main {
	static function main() {
		trace(count());
	}
	macro static function count() {
		var map = new haxe.ds.EnumValueMap<Color, Int>();
		map.set(Green(2), 1);
		map.set(Red, 2);
		return macro $v{Lambda.count(map)};
	}
}";

	static final ARGS = ["--main", "Main", "--js", "test.js"];

	static final TOKENS = new HaxeRequestMethod<{file:FsPath}, Response<Array<Any>>>("display/semanticTokens");
	static final HINTS = new HaxeRequestMethod<{file:FsPath}, Response<Array<Any>>>("display/inlayHints");

	function testTokensWithAMacroThatCallsAnInlineFunction(_) {
		vfs.putContent("Main.hx", MAIN);
		runHaxeJsonCb(ARGS, TOKENS, {file: new FsPath("Main.hx")}, res -> Assert.isTrue(res.length > 0));
	}

	function testHintsWithAMacroThatCallsAnInlineFunction(_) {
		vfs.putContent("Main.hx", MAIN);
		runHaxeJsonCb(ARGS, HINTS, {file: new FsPath("Main.hx")}, res -> Assert.notNull(res));
	}
}
