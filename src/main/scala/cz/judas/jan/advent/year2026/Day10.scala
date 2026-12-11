package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.{InputData, RelativePosition, shortestPath}

object Day10:
  def part1(input: InputData): Long =
    input.whole.split("\n\n")
      .map: inputPart =>
        val graph = InputData.fromString(inputPart).asArray2d
        val robots = graph.indices.filter(pos => graph(pos) == '@')
        robots
          .map: robot =>
            shortestPath(robot)(pos => graph(pos) == 'S'): pos =>
              graph
                .neighbors(pos)
                .filter: x =>
                  val next = graph.get(x)
                  next.contains('.') || next.contains('S')
                .map(_ -> 1)
            .get.toLong
        .sum
      .product

  def part2(input: InputData): Long =
    input.whole.split("\n\n")
      .map: inputPart =>
        val graph = InputData.fromString(inputPart).asArray2d
        val initialRobots = graph.indices.filter(pos => graph(pos) == '@').toSet
        shortestPath(initialRobots)(robots => robots.forall(robot => graph(robot) == 'S')): robots =>
          RelativePosition.horizontalDirections
            .map: dir =>
              robots
                .map: robot =>
                  val next = graph.get(robot + dir)
                  if next.contains('.') || next.contains('S') || next.contains('@') then
                    robot + dir
                  else
                    robot
            .map(_ -> 1)
        .get.toLong
      .product


