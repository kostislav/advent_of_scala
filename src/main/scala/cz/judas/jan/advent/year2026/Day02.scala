package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData

object Day02:
  private val waypoints = "roygbv"

  def part1(input: InputData): Int =
    val waypointsTwice = waypoints * 2
    input.whole.trim.foldLeft(('r', 0)):
      case ((pos, length), next) =>
        val current = waypoints.indexOf(pos)
        (next, length + waypointsTwice.indexOf(next, current + 1) - current)
    ._2

  def part2(input: InputData): Int =
    val instructions = input.whole.trim
    val reversedWaypoints = waypoints.drop(1).reverse
    val furthestColor = instructions.toSet.map(reversedWaypoints.indexOf(_)).max + 1
    instructions.length * 6 - furthestColor

