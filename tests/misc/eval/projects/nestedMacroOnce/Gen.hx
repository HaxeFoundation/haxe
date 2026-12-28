import haxe.macro.Context;
import haxe.macro.Expr;

class Gen {
	#if macro
	public static function build() : Array<Field> {
		var cl = Context.getLocalClass().get().name;
		return [for( i in 0...50 ) {
			name : "f" + i,
			access : [AStatic],
			pos : Context.currentPos(),
			kind : FFun({ args : [], expr : macro Gen.define($v{cl + "_Outer" + i}, Gen.define($v{cl + "_Inner" + i}, null)) }),
		}];
	}
	#end

	// types e (whose macro runs nested in this one), then defines a type : if it runs again, the nested one must not
	public static macro function define( name : String, e : Expr ) {
		// so that the macros of the other classes run meanwhile
		for( i in 0...2000 ) {}
		if( !e.expr.match(EConst(CIdent("null"))) )
			Context.typeExpr(e);
		if( try { Context.getType("gen." + name); true; } catch( _ ) false )
			Context.error('$name expanded twice', Context.currentPos());
		Context.defineType({
			name : name,
			pack : ["gen"],
			pos : Context.currentPos(),
			kind : TDStructure,
			fields : [],
		});
		return macro null;
	}
}
