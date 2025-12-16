package org.merlin.synacor

import scala.collection.mutable

@main def wander(): Unit =
  val queue =
    mutable.Queue(
      (
        commands = Vector.empty[String],
        inventory = init.filter(_.startsWith("take ")).map(_.substring(5)).toSet,
        codes = Set.empty[String],
        visited = Set.empty[String],
        vm = VM.load().copy(input = init.take(22).mkString("", "\n", "\n").toVector),
      )
    )
  while queue.nonEmpty do
    val (commands, inventory, codes, visited, vm0) = queue.dequeue()

    val vm = Iterator.iterate(vm0)(patchOrExecute).find(vm => vm.halted || vm.blocked).get
    if vm.halted then
      println(vm.output.mkString)
      println(commands.mkString("\n"))
      println(codes.mkString("; "))
    else if vm.blocked then
      val output   = vm.output.mkString
      println(output)
      val newCodes = """\b[a-zA-Z]{12}""".r.findAllIn(output).filter(_.count(_.isUpper) > 2).toSet
      val parts0   = output.split("\n\n+")
      val parts    = parts0.drop(parts0.lastIndexWhere(_.startsWith("==")))
      parts
        .find(_.startsWith("=="))
        .filterNot(visited) // disable to get through twisty
        .foreach: description =>
          val items       = for
            items <- parts.find(_.startsWith("Things of interest here:")).toSet
            item  <- items.split('\n').filter(_.startsWith("- "))
          yield item.substring(2)
          val exits       = for
            exits <- parts.find(_.matches("(?s)There (is|are) \\d+ exits?:.*")).toSet
            exit  <- exits.split('\n').filter(_.startsWith("- "))
          yield exit.substring(2)
          val extraCommands = mutable.ArrayBuffer.empty[String]
          items.foreach: item =>
            extraCommands.append(s"take $item").append(s"look $item")
          if items("tablet") then extraCommands.append("use tablet")
          if items("teleporter") then extraCommands.append("use teleporter")
          if (items("can") || items("empty lantern")) && (inventory("can") || inventory("empty lantern")) then
            extraCommands.append("use can")
            extraCommands.append("use lantern")
          if inventory.count(_.contains("coin")) == 5 && description.contains("slots") then
            queue.enqueueAll:
              inventory
                .filter(_.contains("coin"))
                .toVector
                .permutations
                .map: coins =>
                  val coinCommands = coins.map(coin => s"use $coin")
                  (
                    commands = commands ++ coinCommands,
                    inventory = inventory,
                    codes = codes,
                    visited = visited + description,
                    vm = vm
                      .copy(
                        blocked = false,
                        input = coinCommands.mkString("", "\n", "\n").toVector,
                        output = Vector.empty
                      )
                  )
          queue.enqueueAll:
            exits.map: exit =>
              val newCommands = extraCommands.toVector :+ s"go $exit"
              (
                commands = commands ++ newCommands,
                inventory = inventory ++ items,
                codes = codes ++ newCodes,
                visited =
                  if items.nonEmpty then Set.empty
                  else visited + description,
                vm = vm
                  .copy(blocked = false, input = newCommands.mkString("", "\n", "\n").toVector, output = Vector.empty)
              )
