package org.merlin.synacor

@main def decompile(): Unit =
  val vm = VM.load()

  Iterator
    .iterate(0): i =>
      try
        val op = Op(vm.memory.view.drop(i))
        println(s"$i: $op")
        i + 1 + op.argl
      catch
        case _ =>
          i + 1
    .find(_ >= 32768)
