package org.merlin.synacor

import scala.collection.{IndexedSeqView, View}

object CPU:
  import Op.*
  def execute(vm: VM): VM = vm.step match
    case (Halt(), _)                    => vm.copy(halted = true)
    case (Set(a, b), vm)                => vm.set(a, vm.value(b))
    case (Push(a), vm)                  => vm.copy(stack = vm.value(a) +: vm.stack)
    case (Pop(a), vm)                   => vm.set(a, vm.stack.head).copy(stack = vm.stack.tail)
    case (Eq(a, b, c), vm)              => vm.set(a, if vm.value(b) == vm.value(c) then 1 else 0)
    case (Gt(a, b, c), vm)              => vm.set(a, if vm.value(b) > vm.value(c) then 1 else 0)
    case (Jmp(a), vm)                   => vm.copy(pc = vm.value(a))
    case (Jt(a, b), vm)                 => if vm.value(a) != 0 then vm.copy(pc = vm.value(b)) else vm
    case (Jf(a, b), vm)                 => if vm.value(a) == 0 then vm.copy(pc = vm.value(b)) else vm
    case (Add(a, b, c), vm)             => vm.set(a, (vm.value(b) + vm.value(c)) & 32767)
    case (Mult(a, b, c), vm)            => vm.set(a, (vm.value(b) * vm.value(c)) & 32767)
    case (Mod(a, b, c), vm)             => vm.set(a, (vm.value(b) % vm.value(c)) & 32767)
    case (And(a, b, c), vm)             => vm.set(a, vm.value(b) & vm.value(c))
    case (Or(a, b, c), vm)              => vm.set(a, vm.value(b) | vm.value(c))
    case (Not(a, b), vm)                => vm.set(a, ~vm.value(b) & 32767)
    case (Rmem(a, b), vm)               => vm.set(a, vm.memory(vm.value(b)))
    case (Wmem(a, b), vm)               => vm.copy(memory = vm.memory.updated(vm.value(a), vm.value(b)))
    case (Call(a), vm)                  => vm.copy(pc = vm.value(a), stack = vm.pc +: vm.stack)
    case (Ret(), vm)                    => vm.copy(pc = vm.stack.head, stack = vm.stack.tail)
    case (Out(a), vm)                   => vm.copy(output = vm.output :+ vm.value(a).toChar)
    case (In(_), _) if vm.input.isEmpty => vm.copy(blocked = true)
    case (In(a), vm)                    => vm.set(a, vm.input.head.toInt).copy(input = vm.input.tail)
    case (Noop(), vm)                   => vm
    case _                              => ???

enum Op(val argl: Int):
  case Halt()                       extends Op(0)
  case Set(a: Int, b: Int)          extends Op(2)
  case Push(a: Int)                 extends Op(1)
  case Pop(a: Int)                  extends Op(1)
  case Eq(a: Int, b: Int, c: Int)   extends Op(3)
  case Gt(a: Int, b: Int, c: Int)   extends Op(3)
  case Jmp(a: Int)                  extends Op(1)
  case Jt(a: Int, b: Int)           extends Op(2)
  case Jf(a: Int, b: Int)           extends Op(2)
  case Add(a: Int, b: Int, c: Int)  extends Op(3)
  case Mult(a: Int, b: Int, c: Int) extends Op(3)
  case Mod(a: Int, b: Int, c: Int)  extends Op(3)
  case And(a: Int, b: Int, c: Int)  extends Op(3)
  case Or(a: Int, b: Int, c: Int)   extends Op(3)
  case Not(a: Int, b: Int)          extends Op(2)
  case Rmem(a: Int, b: Int)         extends Op(2)
  case Wmem(a: Int, b: Int)         extends Op(2)
  case Call(a: Int)                 extends Op(1)
  case Ret()                        extends Op(0)
  case Out(a: Int)                  extends Op(1)
  case In(a: Int)                   extends Op(1)
  case Noop()                       extends Op(0)

  override def toString: String =
    s"${getClass.getSimpleName.toLowerCase} ${productIterator
        .map(i => i.asInstanceOf[Int])
        .map(i => if i < 32768 then i else s"r${i - 32768}")
        .mkString(" ")}"

object Op:
  def apply(memory: IndexedSeqView[Int]): Op = memory match
    case 0 +: _                 => Halt()
    case 1 +: a +: b +: _       => Set(a, b)
    case 2 +: a +: _            => Push(a)
    case 3 +: a +: _            => Pop(a)
    case 4 +: a +: b +: c +: _  => Eq(a, b, c)
    case 5 +: a +: b +: c +: _  => Gt(a, b, c)
    case 6 +: a +: _            => Jmp(a)
    case 7 +: a +: b +: _       => Jt(a, b)
    case 8 +: a +: b +: _       => Jf(a, b)
    case 9 +: a +: b +: c +: _  => Add(a, b, c)
    case 10 +: a +: b +: c +: _ => Mult(a, b, c)
    case 11 +: a +: b +: c +: _ => Mod(a, b, c)
    case 12 +: a +: b +: c +: _ => And(a, b, c)
    case 13 +: a +: b +: c +: _ => Or(a, b, c)
    case 14 +: a +: b +: _      => Not(a, b)
    case 15 +: a +: b +: _      => Rmem(a, b)
    case 16 +: a +: b +: _      => Wmem(a, b)
    case 17 +: a +: _           => Call(a)
    case 18 +: _                => Ret()
    case 19 +: a +: _           => Out(a)
    case 20 +: a +: _           => In(a)
    case 21 +: _                => Noop()
    case _                      => ???

object `+:`:
  def unapply[A](v: View[A]): Option[(A, View[A])] =
    Option.when(v.nonEmpty):
      v.head -> v.tail
