package unit.issues;

private typedef Issue10089Params = {
	var callback:String->Void;
}

private class Issue10089Callable {
	var callback:String->Void;

	public function new(params:Issue10089Params) {
		callback = params.callback;
	}

	public function invoke() {
		callback("Argument String");
	}
}

private class Issue10089OptionalCallable {
	final callback:Null<String->Void>;

	public function new(?params:Issue10089Params) {
		callback = params == null ? null : params.callback;
	}

	public function invoke() {
		callback("Argument String");
	}
}

private class Issue10089Holder {
	public var callback:String->Void;

	public function new(callback:String->Void) {
		this.callback = callback;
	}

	public dynamic function method(arg:String):Void {}
}

class Issue10089 extends Test {
	static var staticCallback:Null<String->Void>;

	function testConditional() {
		var result = "";
		var params:Issue10089Params = {callback: arg -> result = arg};
		new Issue10089OptionalCallable(params).invoke();
		eq(result, "Argument String");

		checkConditional(params, true);
		eq(result, "local");
		eq(staticCallback, null);
		checkConditional(params, false);
		eq(result, "static");
	}

	function checkConditional(params:Issue10089Params, useLocal:Bool) {
		final local = useLocal ? params.callback : null;
		if (local != null) {
			local("local");
		}
		staticCallback = useLocal ? null : params.callback;
		if (staticCallback != null) {
			staticCallback("static");
		}
	}

	function testStore() {
		var calls = [];
		checkStore({callback: null}, {callback: arg -> calls.push("other " + arg)}, arg -> calls.push(arg));
		eq(calls.join(","), "local,local read,other literal,other anon");
	}

	function checkStore(params:Issue10089Params, other:Issue10089Params, callback:String->Void) {
		params.callback = callback;
		params.callback("local");
		final local = params.callback;
		local("local read");
		params.callback = arg -> other.callback(arg);
		params.callback("literal");
		params.callback = other.callback;
		params.callback("anon");
	}

	function testReadIntoValue() {
		checkReadIntoValue({callback: arg -> forms.push(arg)});
		eq(forms.join(","), "array,array element,constructor,literal,nested");
	}

	function checkReadIntoValue(params:Issue10089Params) {
		forms = [];
		final array = [params.callback, null];
		array[0]("array");
		array[1] = params.callback;
		array[1]("array element");
		new Issue10089Holder(params.callback).callback("constructor");
		final literal:Issue10089Params = {callback: params.callback};
		literal.callback("literal");
		final nested = {params: {callback: literal.callback}};
		nested.params.callback("nested");
	}

	#if !php // can't call a function in an instance field through a structure
	function testInstanceAsStructure() {
		checkInstance(new Issue10089Holder(arg -> forms.push(arg)));
		eq(forms.join(","), "call,local,array,literal,replaced");
	}
	#end

	function checkInstance(params:Issue10089Params) {
		forms = [];
		params.callback("call");
		final local = params.callback;
		local("local");
		[params.callback, null][0]("array");
		final literal:Issue10089Params = {callback: params.callback};
		literal.callback("literal");
		params.callback = arg -> forms.push(arg);
		params.callback("replaced");
	}

	#if !(php || hl) // can't call every function in a field of a Dynamic object
	function testDynamicObject() {
		forms = [];
		checkDynamicObject("anon", {callback: arg -> forms.push(arg)});
		checkDynamicObject("instance", new Issue10089Holder(arg -> forms.push(arg)));
		eq(forms.join(","), "anon,anon local,anon reflect,anon stored,anon set,instance,instance local,instance reflect,instance stored,instance set");
	}
	#end

	function checkDynamicObject(name:String, object:Dynamic) {
		object.callback(name);
		final local:String->Void = object.callback;
		local(name + " local");
		Reflect.callMethod(object, Reflect.field(object, "callback"), [name + " reflect"]);
		object.callback = local;
		object.callback(name + " stored");
		Reflect.setField(object, "callback", local);
		object.callback(name + " set");
	}

	function testDynamicMethod() {
		checkDynamicMethod(new Issue10089Holder(null), {callback: arg -> forms.push(arg)}, true);
		eq(forms.join(","), "array,map,returned,conditional,chain,chain anon,chain var");
	}

	function checkDynamicMethod(holder:Issue10089Holder, params:Issue10089Params, useAnon:Bool) {
		forms = [];
		final array:Array<String->Void> = [arg -> forms.push(arg)];
		holder.method = array[0];
		holder.method("array");
		final map = ["key" => array[0]];
		holder.method = map.get("key");
		holder.method("map");
		holder.method = getCallback();
		holder.method("returned");
		holder.method = useAnon ? params.callback : null;
		holder.method("conditional");
		params.callback = holder.method = holder.callback = getCallback();
		holder.method("chain");
		params.callback("chain anon");
		holder.callback("chain var");
	}

	static var forms:Array<String> = [];

	static function getCallback():String->Void {
		return arg -> forms.push(arg);
	}

	#if lua
	function testRoundTrip() {
		var calls = [];
		checkRoundTrip({callback: arg -> calls.push(arg)}, arg -> calls.push("own " + arg));
		eq(calls.join(","), "literal,own stored");
	}

	function checkRoundTrip(params:Issue10089Params, own:String->Void) {
		// reading a field twice gives the same function
		final first = params.callback;
		staticCallback = params.callback;
		t(Reflect.compareMethods(first, staticCallback));

		// saving and restoring a field doesn't wrap the function again
		for (_ in 0...10) {
			final saved = params.callback;
			params.callback = own;
			params.callback = saved;
		}
		staticCallback = params.callback;
		t(Reflect.compareMethods(first, staticCallback));
		params.callback("literal");

		// a function stored in a field is the same function when read back
		params.callback = own;
		staticCallback = params.callback;
		t(Reflect.compareMethods(own, staticCallback));
		staticCallback("stored");
	}
	#end

	function test() {
		var result = "";
		var callback = function(arg:String) {
			result = arg;
		}
		var callable = new Issue10089Callable({callback: callback});
		callable.invoke();
		eq(result, "Argument String");
	}
}
