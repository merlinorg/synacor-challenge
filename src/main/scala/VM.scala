package org.merlin.synacor

import java.nio.file.{Files, Path}

case class VM(
  pc: Int,
  registers: Vector[Int],
  stack: Vector[Int],
  memory: Array[Int],
  input: Vector[Char],
  output: Vector[Char],
  blocked: Boolean,
  halted: Boolean,
):
  def step: (Op, VM) =
    val op = Op(memory.view.drop(pc))
    op -> copy(pc = pc + 1 + op.argl)

  def set(register: Int, value: Int): VM = copy(registers = registers.updated(register - 32768, value))

  def value(value: Int): Int = if value < 32768 then value else registers(value - 32768)

  override def toString: String =
    s"PC: $pc, ${registers.zipWithIndex.map((r, i) => s"R$i: $r").mkString(", ")}, Stack: [${stack.size}], ${output.mkString}"

object VM:
  def apply(bin: Array[Byte]): VM =
    val memory = Array.ofDim[Int](32768)
    for (i <- bin.indices by 2)
      memory(i / 2) = bin(i) & 0xff | ((bin(i + 1) & 0xff) << 8)

    new VM(
      pc = 0,
      registers = Vector.fill(8)(0),
      stack = Vector.empty,
      memory = memory,
      input = Vector.empty,
      output = Vector.empty,
      blocked = false,
      halted = false,
    )

  def load(): VM =
    VM(Files.readAllBytes(Path.of(classOf[VM].getResource("/challenge.bin").toURI)))
