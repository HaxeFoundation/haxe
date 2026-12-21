package cases;

import utest.Assert;
import sys.thread.Condition;
import sys.thread.Thread;

class TestCondition extends ThreadTestBase {
	function test() {
		final cond = new Condition();
		cond.acquire();
		Thread.create(() -> {
			cond.acquire();
			cond.signal();
			cond.release();
		});
		cond.wait();
		cond.release();
		Assert.pass();
	}

	#if !(hl && hl_ver < version("2.0.0"))
	function testTimedWaitTimesOut() {
		final cond = new Condition();
		cond.acquire();
		final start = haxe.Timer.stamp();
		// a single wait may return true as a spurious wakeup (MSVC reports one
		// when the OS wait returns slightly before the deadline), so keep
		// waiting until a timeout is reported, with a generous upper bound
		var timedOut = false;
		while (haxe.Timer.stamp() - start < 10.0) {
			if (!cond.timedWait(0.1)) {
				timedOut = true;
				break;
			}
		}
		Assert.isTrue(timedOut);
		Assert.isTrue(haxe.Timer.stamp() - start >= 0.05);
		// the mutex must still be held by this thread after the timeout
		final lock = new sys.thread.Lock();
		var acquiredByOther = true;
		Thread.create(() -> {
			acquiredByOther = cond.tryAcquire();
			if (acquiredByOther) {
				cond.release();
			}
			lock.release();
		});
		Assert.isTrue(lock.wait(10.0));
		Assert.isFalse(acquiredByOther);
		cond.release();
	}
	#end

	function testTimedWaitSignaled() {
		final cond = new Condition();
		var ready = false;
		cond.acquire();
		Thread.create(() -> {
			cond.acquire();
			ready = true;
			cond.signal();
			cond.release();
		});
		final deadline = haxe.Timer.stamp() + 10.0;
		while (!ready) {
			final remaining = deadline - haxe.Timer.stamp();
			if (remaining <= 0 || !cond.timedWait(remaining)) {
				break;
			}
		}
		Assert.isTrue(ready);
		cond.release();
	}

	#if !(hl && hl_ver < version("2.0.0"))
	function testTimedWaitNonPositive() {
		final cond = new Condition();
		cond.acquire();
		Assert.isFalse(cond.timedWait(0));
		Assert.isFalse(cond.timedWait(-1));
		Assert.isFalse(cond.timedWait(Math.NaN));
		cond.release();
	}
	#end

	function testTimedWaitHuge() {
		final cond = new Condition();
		var ready = false;
		var timedOut = false;
		cond.acquire();
		Thread.create(() -> {
			cond.acquire();
			ready = true;
			cond.signal();
			cond.release();
		});
		// must neither overflow into an immediate timeout nor into a negative wait
		while (!ready) {
			if (!cond.timedWait(1e12)) {
				timedOut = true;
				break;
			}
		}
		Assert.isFalse(timedOut);
		Assert.isTrue(ready);
		cond.release();
	}

	function testTryAcquire() {
		final cond = new Condition();
		Assert.isTrue(cond.tryAcquire());
		// I would prefer to specify it to be not recursive...
		// Assert.isFalse(cond.tryAcquire());
		cond.release();
	}

	function testGCDuringWait() {
		final cond = new Condition();

		cond.acquire();
		Thread.create(() -> {
			cond.acquire();
			cond.signal();
			cond.wait();
			cond.release();
		});
		// wait for signal from thread
		cond.wait();

		#if cpp
		cpp.vm.Gc.run(true);
		#elseif hl
		hl.Gc.major();
		#elseif interp
		eval.vm.Gc.full_major();
		#elseif neko
		neko.vm.Gc.run(true);
		#end

		cond.signal();
		cond.release();

		utest.Assert.pass();
	}
}
