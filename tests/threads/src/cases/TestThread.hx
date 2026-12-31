package cases;

#if eval
import haxe.ds.ObjectMap;
import sys.thread.Lock;
import sys.thread.Thread;
#end

class TestThread extends utest.Test {
	#if eval
	function testIssue13302_currentAsMapKey() {
		var map = new ObjectMap<{}, String>();
		map.set(cast Thread.current(), "main");
		equals("main", map.get(cast Thread.current()));

		var lock = new Lock();
		var ready = new Lock();
		var inThread = null;
		var thread = Thread.create(() -> {
			ready.wait();
			inThread = map.get(cast Thread.current());
			lock.release();
		});
		equals(null, map.get(cast thread));
		map.set(cast thread, "created");
		ready.release();
		isTrue(lock.wait(5));
		equals("created", inThread);
		equals("main", map.get(cast Thread.current()));
	}
	#end
}
