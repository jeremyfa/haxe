package cases;

import haxe.Json;
import haxe.display.Diagnostic;
import haxe.display.Display;
import haxe.display.FsPath;
import haxe.display.Server;
import haxeserver.HaxeServerAsync;
import haxeserver.HaxeServerRequestResult;
import haxeserver.process.HaxeServerProcessNode;
import utest.Assert;

using StringTools;

/**
	Completion, hover and diagnostics keep the modules that depend on an edited file
	(`-D display-keep-dependents`, on by default for these requests, off with
	`-D display-keep-dependents-off`). What they answer must be what Haxe answers without it.
**/
class KeepDependents extends TestCase {
	static final MAIN = "class Main {
	static function main() {
		var v:Int = Dep.value();
		trace(v);
	}
}";

	static final DEP = "class Dep {
	public static function value():Int {
		return 1;
	}
}";

	static final DEP_BODY = "class Dep {
	public static function value():Int {
		return 2 + 3;
	}
}";

	static final DEP_STRING = "class Dep {
	public static function value():String {
		return 'a';
	}
}";

	static final DEP_RENAMED = "class Dep {
	public static function value2():Int {
		return 1;
	}
}";

	static final DEP_ABSTRACT = "abstract Dep(Int) {
	public static function value():Int {
		return 1;
	}
}";

	static final ARGS = ["--main", "Main", "--js", "test.js"];
	static final OFF = ["-D", "display-keep-dependents-off"];

	function putFiles(dep:String) {
		vfs.putContent("Main.hx", MAIN);
		vfs.putContent("Dep.hx", dep);
	}

	function edit(file:String, content:String) {
		vfs.putContent(file, content);
	}

	static function messagesOf(res:haxe.ds.ReadOnlyArray<{file:FsPath, diagnostics:haxe.ds.ReadOnlyArray<Diagnostic<Any>>}>) {
		var l = [];
		for (f in res)
			for (d in f.diagnostics)
				l.push(Std.string(d.args));
		return l.join("\n");
	}

	static final TOP = "class Main {
	static function main() {
		var v:Int = Mid.twice();
		trace(v);
	}
}";

	static final MID = "class Mid {
	public static function twice():Int {
		return Dep.value() * 2;
	}
}";

	// Dep <- Mid <- Main: a change in the body of Dep does not make Mid be typed again
	function testBodyEditKeepsDependents(_) {
		vfs.putContent("Main.hx", TOP);
		vfs.putContent("Mid.hx", MID);
		vfs.putContent("Dep.hx", DEP);
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Main.hx")}, res -> Assert.equals("", messagesOf(res)));
		edit("Dep.hx", DEP_BODY);
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Dep.hx")});
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Main.hx")}, res -> Assert.equals("", messagesOf(res)));
		Assert.isTrue(hasMessage("reusing Mid"));
		Assert.isFalse(hasMessage("skipping Mid"));
	}

	function testBodyEditWithTheModeOff(_) {
		vfs.putContent("Main.hx", TOP);
		vfs.putContent("Mid.hx", MID);
		vfs.putContent("Dep.hx", DEP);
		runHaxeJsonCb(ARGS.concat(OFF), DisplayMethods.Diagnostics, {file: new FsPath("Main.hx")}, res -> Assert.equals("", messagesOf(res)));
		edit("Dep.hx", DEP_BODY);
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Dep.hx")});
		runHaxeJsonCb(ARGS.concat(OFF), DisplayMethods.Diagnostics, {file: new FsPath("Main.hx")}, res -> Assert.equals("", messagesOf(res)));
		Assert.isFalse(hasMessage("reusing Mid"));
	}

	function testSignatureChangeReachesDependents(_) {
		putFiles(DEP);
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Main.hx")}, res -> Assert.equals("", messagesOf(res)));
		edit("Dep.hx", DEP_STRING);
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Dep.hx")});
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Dep.hx")}, res -> Assert.equals("", messagesOf(res)));
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Main.hx")}, res -> Assert.stringContains("String should be Int", messagesOf(res)));
		edit("Dep.hx", DEP);
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Dep.hx")});
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Dep.hx")}, res -> Assert.equals("", messagesOf(res)));
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Main.hx")}, res -> Assert.equals("", messagesOf(res)));
	}

	function testRenamedMethodReachesDependents(_) {
		putFiles(DEP);
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Main.hx")}, res -> Assert.equals("", messagesOf(res)));
		edit("Dep.hx", DEP_RENAMED);
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Dep.hx")});
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Main.hx")}, res -> Assert.notEquals("", messagesOf(res)));
		edit("Dep.hx", DEP);
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Dep.hx")});
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Main.hx")}, res -> Assert.equals("", messagesOf(res)));
	}

	function testTypeThatChangesKind(_) {
		putFiles(DEP);
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Main.hx")}, res -> Assert.equals("", messagesOf(res)));
		edit("Dep.hx", DEP_ABSTRACT);
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Dep.hx")});
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Dep.hx")}, res -> Assert.equals("", messagesOf(res)));
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Main.hx")}, res -> Assert.equals("", messagesOf(res)));
		Assert.isFalse(hasErrorMessage("should be Dep"));
	}

	// The errors only: the check of the whole project tells the warnings of the standard library too
	static function errorsOf(res:haxe.ds.ReadOnlyArray<{file:FsPath, diagnostics:haxe.ds.ReadOnlyArray<Diagnostic<Any>>}>) {
		var l = [];
		for (f in res)
			for (d in f.diagnostics)
				if (d.severity == Error)
					l.push(Std.string(d.args));
		return l.join("\n");
	}

	static final DEP_BROKEN = "class Dep {
	public static function value():Int {
		return 'a';
	}
}";

	// The diagnostics of no file check the whole project: a file edited since the cache was filled is typed again,
	// although no request is about it
	function testGlobalCheckSeesAnEditedFile(_) {
		vfs.putContent("Main.hx", TOP);
		vfs.putContent("Mid.hx", MID);
		vfs.putContent("Dep.hx", DEP);
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {}, res -> Assert.equals("", errorsOf(res)));
		edit("Dep.hx", DEP_BROKEN);
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Dep.hx")});
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {}, res -> Assert.stringContains("String should be Int", errorsOf(res)));
		edit("Dep.hx", DEP_BODY);
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Dep.hx")});
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {}, res -> Assert.equals("", errorsOf(res)));
		// What depends on Dep was kept: only Dep was typed again
		Assert.isFalse(hasMessage("skipping Mid"));
	}

	// The diagnostics of a file collect the errors of the others without being told they have some: a module typed
	// with an error is left out of the cache, and the check of the whole project that comes after types it again
	function testGlobalCheckAfterTheDiagnosticsOfAnotherFile(_) {
		vfs.putContent("Main.hx", TOP);
		vfs.putContent("Mid.hx", MID);
		vfs.putContent("Dep.hx", DEP_BROKEN);
		runHaxe(ARGS);
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Main.hx")}, res -> {});
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {}, res -> Assert.stringContains("String should be Int", errorsOf(res)));
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {}, res -> Assert.stringContains("String should be Int", errorsOf(res)));
	}

	// When what a file shows changed, its dependents are stale once the check that typed it is cached: the next check
	// types them, and tells their errors. Putting the file back, they are typed once more, then the checks are quiet.
	function testGlobalCheckReachesDependentsOfASignatureChange(_) {
		putFiles(DEP);
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {}, res -> Assert.equals("", errorsOf(res)));
		edit("Dep.hx", DEP_STRING);
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Dep.hx")});
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {}, res -> {});
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {}, res -> Assert.stringContains("String should be Int", errorsOf(res)));
		var withTheModeOff = "";
		runHaxeJsonCb(ARGS.concat(OFF), DisplayMethods.Diagnostics, {}, res -> withTheModeOff = errorsOf(res));
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {}, res -> Assert.equals(withTheModeOff, errorsOf(res)));
		edit("Dep.hx", DEP);
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Dep.hx")});
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {}, res -> {});
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {}, res -> Assert.equals("", errorsOf(res)));
		Assert.isFalse(hasErrorMessage("should be"));
	}

	// A macro of a file typed again: the interpreter must run the code of the new class (issue 9077 after an edit)
	function testMacroOfAnEditedFile(_) {
		var main = Marker.extractMarkers("class Main {
	macro static function m():haxe.macro.Expr {
		return macro 'text';
	}

	static function main() {
		var str = m();
		st{-1-}r;
	}
}");
		vfs.putContent("Main.hx", main.source);
		runHaxeJsonCb(ARGS, DisplayMethods.Hover, {file: new FsPath("Main.hx"), offset: main.markers[1]}, res -> Assert.equals("String", strType(res.item.type)));
		var edited = main.source.replace("return macro 'text';", "trace('built'); return macro 'text';");
		vfs.putContent("Main.hx", edited);
		var main2 = Marker.extractMarkers(edited.replace("str;", "st{-1-}r;"));
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Main.hx")});
		runHaxeJsonCb(ARGS, DisplayMethods.Hover, {file: new FsPath("Main.hx"), offset: main2.markers[1]}, res -> Assert.equals("String", strType(res.item.type)));
		runHaxeJsonCb(ARGS, DisplayMethods.Hover, {file: new FsPath("Main.hx"), offset: main2.markers[1]}, res -> Assert.equals("String", strType(res.item.type)));
	}

	// A compilation fills the cache, then requests come: they share it (issue 8991 after an edit)
	function testCompilationThenRequests(_) {
		var main = Marker.extractMarkers("class Main {
	static function main() {
		var v:Int = Dep.va{-1-}lue();
		trace(Dep.{-2-}value());
	}
}");
		vfs.putContent("Main.hx", main.source);
		vfs.putContent("Dep.hx", DEP);
		runHaxe(ARGS);
		assertSuccess();
		edit("Dep.hx", DEP_BODY);
		runHaxeJson([], ServerMethods.Invalidate, {file: new FsPath("Dep.hx")});
		runHaxeJson(ARGS, DisplayMethods.Hover, {file: new FsPath("Main.hx"), offset: main.markers[1]});
		Assert.equals(DisplayItemKind.ClassField, parseHover().result.item.kind);
		runHaxeJson(ARGS, DisplayMethods.Completion, {file: new FsPath("Main.hx"), offset: main.markers[2], wasAutoTriggered: true});
		assertClassField(parseCompletion(), "value");
		runHaxeJsonCb(ARGS, DisplayMethods.Diagnostics, {file: new FsPath("Dep.hx")}, res -> Assert.equals("", messagesOf(res)));
		runHaxe(ARGS);
		assertSuccess();
		Assert.isFalse(hasErrorMessage("should be"));
	}

	// The cache holds the file as a compilation parsed it: the dot is not marked there
	function testForwardedAbstractFromTheCache(_) {
		var main = Marker.extractMarkers("class Main {
	static function main() {
		var ro:ReadOnly<Int> = [1, 2];
		trace(ro.{-1-}indexOf(1));
	}
}");
		vfs.putContent("Main.hx", main.source);
		vfs.putContent("ReadOnly.hx", "@:forward(indexOf, length)
abstract ReadOnly<T>(Array<T>) from Array<T> {
	public var original(get, never):Array<T>;
	inline function get_original():Array<T> return this;
}");
		runHaxe(ARGS.concat(["--no-output"]));
		assertSuccess();
		runHaxeJson(ARGS, DisplayMethods.Completion, {file: new FsPath("Main.hx"), offset: main.markers[1], wasAutoTriggered: true});
		var completion = parseCompletion();
		assertClassField(completion, "original");
		assertClassField(completion, "indexOf");
		assertHasNoCompletion(completion, item -> switch item.kind {
			case ClassField: item.args.field.name == "push";
			case _: false;
		});
	}

	/**
		Seeded sequences of edits and requests on a small generated project, asked of a server with
		the mode and of one without it: every answer must be the same.
	**/
	@:async function testSeededSequences(async:utest.Async) {
		async.setTimeout(240000);
		var reference:HaxeServerAsync = null;
		var seeds = [1, 2, 3];
		var count = 8;
		var steps = 40;
		var seed = 0;
		var rnd = 0;
		function next(n:Int) {
			rnd = (rnd * 1103515245 + 12345) & 0x7fffffff;
			return rnd % n;
		}
		var returns:Array<String> = [];
		var names:Array<String> = [];
		var constants:Array<Int> = [];
		function source(i:Int) {
			var ret = returns[i];
			var value = ret == "Int" ? '${constants[i]}' : '"s${constants[i]}"';
			var buf = new StringBuf();
			buf.add('class M$i {\n');
			buf.add('\tpublic static function ${names[i]}():$ret {\n\t\treturn $value;\n\t}\n\n');
			buf.add('\tpublic static function use():Int {\n\t\tvar total = ${constants[i]};\n');
			for (j in 0...i)
				if ((i + j) % 2 == 0 || j == i - 1)
					buf.add('\t\tvar v$j:Int = M$j.f$j();\n\t\ttotal += v$j;\n');
			buf.add('\t\treturn total;\n\t}\n}\n');
			return buf.toString();
		}
		function mainSource() {
			var buf = new StringBuf();
			buf.add('class Main {\n\tstatic function main() {\n');
			for (i in 0...count)
				buf.add('\t\ttrace(M$i.use());\n');
			buf.add('\t}\n}\n');
			return buf.toString();
		}
		function request(target:HaxeServerAsync, args:Array<String>, method:String, params:Dynamic, done:String->Void) {
			var json = Json.stringify({method: method, id: 1, params: params});
			target.rawRequest(args.concat(["--display", json]), null, function(result:HaxeServerRequestResult) {
				var answer = try Json.parse(result.stderr).result.result catch (e:Dynamic) result.stderr;
				done(normalize(method, answer));
			}, err -> done("ERROR " + err));
		}
		function both(method:String, params:Dynamic, done:(String, String) -> Void) {
			request(server, ARGS, method, params, a -> request(reference, ARGS.concat(OFF), method, params, b -> done(a, b)));
		}
		function invalidate(file:String, done:() -> Void) {
			var json = Json.stringify({method: "server/invalidate", id: 1, params: {file: file}});
			server.rawRequest(["--display", json], null, _ -> reference.rawRequest(["--display", json], null, _ -> done(), _ -> done()), _ -> done());
		}
		function finish() {
			reference.stop();
			async.done();
		}
		var startSeed:() -> Void = null;
		function step(n:Int) {
			if (n == steps) {
				startSeed();
				return;
			}
			var i = next(count);
			var file = 'M$i.hx';
			var r = next(10);
			if (r < 3) {
				// a body changes
				constants[i] = next(100);
				vfs.putContent(file, source(i));
				invalidate(file, () -> step(n + 1));
			} else if (r < 5) {
				// what the module shows changes, then is often put back
				if (next(2) == 0)
					returns[i] = returns[i] == "Int" ? "String" : "Int";
				else
					names[i] = names[i] == 'f$i' ? 'g$i' : 'f$i';
				vfs.putContent(file, source(i));
				invalidate(file, () -> step(n + 1));
			} else {
				var what = r < 8 ? "display/diagnostics" : "display/completion";
				var params:Dynamic = {file: file};
				if (what == "display/completion") {
					var content = source(i);
					var dot = content.lastIndexOf("M0.");
					if (dot < 0) {
						step(n + 1);
						return;
					}
					params = {file: file, offset: dot + 3, wasAutoTriggered: true};
				}
				both(what, params, (a, b) -> {
					Assert.equals(b, a, 'seed $seed, step $n, $what of $file');
					step(n + 1);
				});
			}
		}
		startSeed = function() {
			if (seeds.length == 0) {
				finish();
				return;
			}
			seed = seeds.shift();
			rnd = seed;
			var files = ["Main.hx"];
			for (i in 0...count) {
				returns[i] = "Int";
				names[i] = 'f$i';
				constants[i] = i;
				vfs.putContent('M$i.hx', source(i));
				files.push('M$i.hx');
			}
			vfs.putContent("Main.hx", mainSource());
			function invalidateAll() {
				if (files.length > 0)
					invalidate(files.shift(), invalidateAll);
				else
					both("display/diagnostics", {file: "Main.hx"}, (a, b) -> {
						Assert.equals(b, a, 'seed $seed, start');
						step(0);
					});
			}
			invalidateAll();
		};
		reference = new HaxeServerAsync(() -> new HaxeServerProcessNode("haxe", ["-v", "--cwd", testDir], {}, () -> startSeed()));
	}

	static function normalize(method:String, answer:Dynamic):String {
		if (method == "display/diagnostics") {
			var l = [];
			if (answer is Array)
				for (f in (answer : Array<Dynamic>))
					for (d in (f.diagnostics : Array<Dynamic>))
						l.push('${Std.string(d.args)} ${Json.stringify(d.range)}');
			l.sort(Reflect.compare);
			return l.join("\n");
		}
		if (method == "display/completion") {
			if (answer == null || answer.items == null)
				return "no completion";
			var l = [];
			for (item in (answer.items : Array<Dynamic>))
				l.push(item.kind + " " + (item.args != null && item.args.field != null ? item.args.field.name : ""));
			l.sort(Reflect.compare);
			return l.join("\n");
		}
		return Json.stringify(answer);
	}
}
