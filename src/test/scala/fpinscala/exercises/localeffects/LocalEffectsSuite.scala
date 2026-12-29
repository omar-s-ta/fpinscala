package fpinscala.exercises.localeffects

import fpinscala.answers.localeffects as Answers
import fpinscala.answers.testing.exhaustive.*
import fpinscala.exercises.common.Common.*
import fpinscala.exercises.common.PropSuite

import scala.concurrent.duration.*

class LocalEffectsSuite extends PropSuite:

  test("STArray.fill")(genNonEmptyList(Gen.int)): xs =>
    val updates = xs.zipWithIndex.map((v, i) => i -> (v + 1)).toMap
    val actual = ST.run(
      [S] =>
        () =>
          for
            arr <- STArray.fromList[S, Int](xs)
            _ <- arr.fill(updates)
            res <- arr.freeze
          yield res
    )
    assertEquals(actual, xs.map(_ + 1))

  test("Immutable.partition matches answer key on small lists")(genNonEmptyList(Gen.int)): xs =>
    val r = xs.length - 1
    val pivot = r / 2
    val actual = ST.run(
      [S] =>
        () =>
          for
            arr <- STArray.fromList[S, Int](xs)
            j <- Immutable.partition(arr, 0, r, pivot)
            res <- arr.freeze
          yield (j, res)
    )
    val expected = Answers.ST.run(
      [S] =>
        () =>
          for
            arr <- Answers.STArray.fromList[S, Int](xs)
            j <- Answers.Immutable.partition(arr, 0, r, pivot)
            res <- arr.freeze
          yield (j, res)
    )
    assertEquals(actual, expected)

  test("mechanism: `else s` re-runs the accumulated ST program 2^n times; `else ST(j)` runs it once")(Gen.unit(())):
    _ =>
      val steps = 5

      val buggyRuns = ST.run(
        [S] =>
          () =>
            for
              counter <- STRef[S, Int](0)
              // Fresh `counter.read` on every execution of `init`
              init = ST[S, Unit](()).flatMap(_ => counter.read.flatMap(n => counter.write(n + 1)).map(_ => 0))
              _ <- (0 until steps).foldLeft(init): (s, _) =>
                for
                  j <- s // 1st run of `s`
                  ns <- s // `else s`: 2nd run of `s`! Doubles every step -> 2^steps
                yield ns
              total <- counter.read
            yield total
      )

      val fixedRuns = ST.run(
        [S] =>
          () =>
            for
              counter <- STRef[S, Int](0)
              init = ST[S, Unit](()).flatMap(_ => counter.read.flatMap(n => counter.write(n + 1)).map(_ => 0))
              _ <- (0 until steps).foldLeft(init): (s, _) =>
                for
                  j <- s // runs `s` once
                  ns <- ST[S, Int](j) // wraps pure `Int` `j`; does NOT re-run `s`
                yield ns
              total <- counter.read
            yield total
      )

      assertEquals(buggyRuns, 1 << steps) // 32 executions for 5 steps!
      assertEquals(fixedRuns, 1) // 1 execution

  test("Immutable.partition runs in O(n), not O(2^n) (exposes `else s` bug)")(Gen.unit(())): _ =>
    // Array: [0, 2, 3, ..., 23, 1], pivot at last index (value = 1).
    // i = 0 has 0 < 1 (1 swap), then all 22 elements in 1..22 are >= 1 (hit `else`),
    // re-running `a.swap(0, 0)` 2^22 = 4,194,304 times with `else s` instead of once!
    val xs = (0 :: (2 to 23).toList) :+ 1
    val r = xs.length - 1

    val t0 = System.nanoTime()
    val (j, _) = ST.run(
      [S] =>
        () =>
          for
            arr <- STArray.fromList[S, Int](xs)
            j <- Immutable.partition(arr, 0, r, pivot = r)
            res <- arr.freeze
          yield (j, res)
    )
    val elapsedMs = (System.nanoTime() - t0).nanos.toMillis

    assertEquals(j, 1)
    assert(
      elapsedMs < 50L,
      s"Immutable.partition took ${elapsedMs}ms on ${xs.length} elements (expected < 50ms); `else s` caused O(2^n) re-execution"
    )
