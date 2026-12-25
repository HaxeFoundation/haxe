/*
 * Copyright (C)2005-2019 Haxe Foundation
 *
 * Permission is hereby granted, free of charge, to any person obtaining a
 * copy of this software and associated documentation files (the "Software"),
 * to deal in the Software without restriction, including without limitation
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,
 * and/or sell copies of the Software, and to permit persons to whom the
 * Software is furnished to do so, subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in
 * all copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
 * AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
 * DEALINGS IN THE SOFTWARE.
 */

package hl;

extern class Api {
	static inline function rethrow(v:Dynamic):Void {
		untyped $rethrow(v);
	}
	static inline function unsafeCast<From,To>(v:From):To {
		return untyped $unsafecast(v);
	}
	@:hlNative("std", "obj_get_field") static function getField(obj:Dynamic, hash:Int):Dynamic;
	@:hlNative("std", "obj_set_field") static function setField(obj:Dynamic, hash:Int, value:Dynamic):Void;
	@:hlNative("std", "obj_has_field") @:hlNoStore static function hasField(obj:Dynamic, hash:Int):Bool;
	@:hlNative("std", "obj_delete_field") static function deleteField(obj:Dynamic, hash:Int):Bool;
	@:hlNative("std", "call_method") static function callMethod(f:haxe.Constraints.Function, args:NativeArray<Dynamic>):Dynamic;
	@:hlNative("std", "get_closure_value") static function getClosureValue(f:haxe.Constraints.Function):Dynamic;
	@:hlNative("std", "make_closure") static function makeClosure(f:haxe.Constraints.Function, v:Dynamic):Dynamic;
	@:hlNative("std", "no_closure") static function noClosure(f:haxe.Constraints.Function):haxe.Constraints.Function;
	@:hlNative("std", "value_cast") static function safeCast(v:Dynamic, t:Type):Dynamic;
	@:hlNative("std", "make_var_args") static function makeVarArgs(v:NativeArray<Dynamic>->Dynamic):haxe.Constraints.Function;
	@:hlNative("std", "get_virtual_value") @:hlNoStore static function getVirtualValue(v:Dynamic):Dynamic;
	@:hlNative("std", "set_error_handler") static function setErrorHandler(v:Dynamic->Void):Void;
	@:hlNative("std", "breakpoint") static function breakPoint():Void;
	@:hlNative("std", "sys_is64") static function is64():Bool;
	@:hlNative("std", "ptr_compare") @:hlNoStore static function comparePointer(a:Dynamic, b:Dynamic):Int;
	#if (hl_ver >= version("1.12.0"))
	@:hlNative("std", "is_prim_loaded") @:hlNoStore static function isPrimLoaded(f:haxe.Constraints.Function):Bool;
	@:hlNative("?std", "mem_compact") static function compact<T>( v : T, exclude : hl.NativeArray<Dynamic>, flags : Int, outCount : hl.Ref<Int> ) : T;
	@:hlNative("?std", "sys_check_reload") static function checkReload( ?debugFile : hl.Bytes ) : Bool;
	#end
	#if (hl_ver >= version("1.13.0"))
	@:hlNative("?std", "sys_has_debugger") static function hasDebugger() : Bool;
	#end
	#if (hl_ver >= version("1.16.0"))
	#if !hl_legacy32
	@:hlNative("?std", "register_guid_name") private static function _registerGUIDName( guid : hl.I64, bytes : hl.Bytes ) : Void;
	static inline function registerGUIDName( guid : GUID, name : Null<String> ) {
		_registerGUIDName(guid, @:privateAccess name?.bytes);
	}
	@:hlNative("?std", "sys_timestamp_ms") static function timestampMs():haxe.Int64;
	#end
	@:hlNative("?std", "sys_resolve_type") static function resolveTypeDyn( t : hl.Type, gt : hl.Type ) : Dynamic;
	@:hlNative("?std", "sys_load_plugin") private static function _loadPlugin( file : hl.Bytes ) : Bool;
	static inline function loadPlugin( file : String ) : Bool { return _loadPlugin(@:privateAccess file.bytes); }
	#end
}
