package org.merlin.synacor

import scala.io.StdIn

@main def play(): Unit =
  Iterator
    .iterate(VM.load().copy(input = init.mkString("", "\n", "\n").toVector)): vm =>
      if !vm.blocked then patchOrExecute(vm)
      else
        System.out.print(vm.output.mkString)
        vm.copy(blocked = false, input = StdIn.readLine("> ").toVector :+ '\n', output = Vector.empty)
    .find: vm =>
      vm.halted
    .foreach: vm =>
      System.out.print(vm.output.mkString)
