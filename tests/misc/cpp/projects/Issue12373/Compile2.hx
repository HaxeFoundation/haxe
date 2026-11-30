function main() {
	new Child();
}

class Parent {
	public function new() {}
}

@:native("Parent")
class Child extends Parent {}
