package org.merlin.synacor

// 5483: set r0 4
// 5486: set r1 1
// 5489: call 6027
// 5491: eq r1 r0 6
// 5495: jf r1 5579
def patchOrExecute(vm: VM): VM =
  if vm.input.startsWith("patch vm\n") then
    vm.copy(
      input = vm.input.drop(9),
      memory = (5483 until 5498).foldLeft(vm.memory)(_.updated(_, 21)),
      registers = vm.registers.updated(7, 25734),
    )
  else CPU.execute(vm)
