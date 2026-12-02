package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData

object Day02:
  def part1(input: InputData): Int =
    val waypoints = "roygbvroygbv"
    input.whole.trim.foldLeft(('r', 0)):
      case ((pos, length), next) =>
        val current = waypoints.indexOf(pos)
        (next, length + waypoints.indexOf(next, current + 1) - current)
    ._2

  def part2(input: InputData): Int =
    input.whole.trim.length * 6 - 5

