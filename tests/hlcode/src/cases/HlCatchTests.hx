package cases;

/**
	Tests the `catch` opcodes emitted after `trap`, which tell the VM the exception types handled by a `try`.
**/
class HlCatchTests {
	/**
		Typed catches: one `catch` per type, even when the optimizer negates the type check.
	**/
	@:hl(<>
		fun@N(Nh) (():void):void
		r0 ():void
		r1 dyn
		r2 void
		r3 dyn
		r4 haxe.Exception
		r5 bool
		r6 $String
		r7 haxe.io.$Eof
		@0 trap 1, 6
		@1 catch $0
		@2 catch $1
		@3 nullcheck 0
		@4 callclosure 2, 0()
		@5 endtrap true
		@6 jalways 12
		@7 call 4, haxe.Exception.caught(1)
		@8 nullcheck 4
		@9 callmethod 3, 4[0]()
		@A global 6, $0
		@B call 5, Std.isOfType(3,6)
		@C not 5,5
		@D jfalse 5,5
		@E global 7, $1
		@F call 5, Std.isOfType(4,7)
		@10 not 5,5
		@11 jfalse 5,1
		@12 rethrow 1
		@13 ret 2
	</>)
	public static function typedCatches(f:Void->Void) {
		try {
			f();
		} catch (e:String) {
		} catch (e:haxe.io.Eof) {
		}
	}

	/**
		`catch(e:Dynamic)` handles everything: no `catch` at all.
	**/
	@:hl(<>
		fun@N(Nh) (():void):void
		r0 ():void
		r1 dyn
		r2 void
		r3 dyn
		r4 bool
		r5 haxe.Exception
		r6 $String
		@0 trap 1, 4
		@1 nullcheck 0
		@2 callclosure 2, 0()
		@3 endtrap true
		@4 jalways 5
		@5 call 5, haxe.Exception.caught(1)
		@6 nullcheck 5
		@7 callmethod 3, 5[0]()
		@8 global 6, $0
		@9 call 4, Std.isOfType(3,6)
		@A ret 2
	</>)
	public static function dynamicCatch(f:Void->Void) {
		try {
			f();
		} catch (e:String) {
		} catch (e:Dynamic) {
		}
	}

	/**
		`catch(e:haxe.Exception)` handles everything: no `catch` at all.
	**/
	@:hl(<>
		fun@N(Nh) (():void):void
		r0 ():void
		r1 dyn
		r2 void
		r3 dyn
		r4 bool
		r5 haxe.Exception
		r6 $String
		@0 trap 1, 4
		@1 nullcheck 0
		@2 callclosure 2, 0()
		@3 endtrap true
		@4 jalways 5
		@5 call 5, haxe.Exception.caught(1)
		@6 nullcheck 5
		@7 callmethod 3, 5[0]()
		@8 global 6, $0
		@9 call 4, Std.isOfType(3,6)
		@A ret 2
	</>)
	public static function exceptionCatch(f:Void->Void) {
		try {
			f();
		} catch (e:String) {
		} catch (e:haxe.Exception) {
		}
	}

	/**
		`catch(e)` using `e` handles everything: no `catch`, no type check.
	**/
	@:hl(<>
		fun@N(Nh) (():void,(haxe.Exception):void):void
		r0 ():void
		r1 (haxe.Exception):void
		r2 dyn
		r3 void
		r4 haxe.Exception
		@0 trap 2, 4
		@1 nullcheck 0
		@2 callclosure 3, 0()
		@3 endtrap true
		@4 jalways 3
		@5 call 4, haxe.Exception.caught(2)
		@6 nullcheck 1
		@7 callclosure 3, 1(4)
		@8 ret 3
	</>)
	public static function untypedCatch(f:Void->Void, h:haxe.Exception->Void) {
		try {
			f();
		} catch (e) {
			h(e);
		}
	}

	/**
		A `try` nested in a catch body has its own `catch`, not added to the outer `try`.
	**/
	@:hl(<>
		fun@N(Nh) (():void):void
		r0 ():void
		r1 dyn
		r2 void
		r3 dyn
		r4 bool
		r5 haxe.Exception
		r6 $String
		r7 haxe.io.$Eof
		@0 trap 1, 5
		@1 catch $0
		@2 nullcheck 0
		@3 callclosure 2, 0()
		@4 endtrap true
		@5 jalways 22
		@6 call 5, haxe.Exception.caught(1)
		@7 nullcheck 5
		@8 callmethod 3, 5[0]()
		@9 global 6, $0
		@A call 4, Std.isOfType(3,6)
		@B jfalse 4,15
		@C trap 3, 5
		@D catch $1
		@E nullcheck 0
		@F callclosure 2, 0()
		@10 endtrap true
		@11 jalways 8
		@12 call 5, haxe.Exception.caught(3)
		@13 global 7, $1
		@14 call 4, Std.isOfType(5,7)
		@15 jfalse 4,3
		@16 nullcheck 0
		@17 callclosure 2, 0()
		@18 jalways 1
		@19 rethrow 3
		@1A jalways 1
		@1B rethrow 1
		@1C ret 2
	</>)
	public static function nestedCatch(f:Void->Void) {
		try {
			f();
		} catch (e:String) {
			try {
				f();
			} catch (e:haxe.io.Eof) {
				f();
			}
		}
	}
}
