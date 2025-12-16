package org.merlin.synacor

import scala.collection.mutable
import scala.collection.parallel.CollectionConverters.*

/*

r0 = 4
r1 = 1

6027: jt r0 6035
6030: add r0 r1 1
6034: ret
6035: jt r1 6048
6038: add r0 r0 32767
6042: set r1 r7
6045: call 6027
6047: ret
6048: push r0
6050: add r1 r1 32767
6054: call 6027
6056: set r1 r0
6059: pop r0
6061: add r0 r0 32767
6065: call 6027
6067: ret

if !r0 THEN
  r0 = r1 + 1
  return
else if !r1 then
  r0 = r0 -1
  r1 = r7
  loop
  return
else
  push r0
  r1 = r1 - 1
  loop
  r1 = r0
  pop r0
  r0 = r0 - 1
  loop

 */
@main def solveR7(): Unit =
  def test(r7: Int): Int =
    val cache                       = mutable.Map.empty[(Int, Int), Int]
    def loop(r0: Int, r1: Int): Int =
      cache.getOrElseUpdate(
        r0 -> r1,
        if r0 == 0 then (r1 + 1) & 32767
        else if r1 == 0 then loop((r0 - 1) & 32767, r7)
        else loop((r0 - 1) & 32767, loop(r0, (r1 - 1) & 32767))
      )
    loop(4, 1)
  println((0 to 32768).par.find(x => test(x) == 6))
// Some(25734)
