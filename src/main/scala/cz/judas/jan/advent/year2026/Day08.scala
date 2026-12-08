package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.{InputData, substringAfter}

import scala.annotation.tailrec

object Day08:
  def part1(input: InputData): String =
    val Input(seed, start, length) = parseInput(input)
    solve(seed, start, length)

  def part2(input: InputData): String =
    val Input(seed, start, length) = parseInput(input)
    solve(seed, start + 100000000000000L, length)

  private def solve(seed: String, start: Long, length: Int): String =
    (0 until length).map(i => passwordChar(seed, start + i - 1)).mkString("")

  @tailrec
  private def passwordChar(seed: String, position: Long): Char =
    val seedLength = seed.length
    if position < seedLength then
      seed(position.toInt)
    else
      val n = ((1.0 + Math.sqrt(1 + 8 * position - 8 * seedLength)) / 2).floor.toLong
      val blockStart = seedLength + n * (n - 1) / 2
      val offset = position - blockStart
      passwordChar(seed, n - 1 + n - 1 - offset)

  private def parseInput(input: InputData): Input =
    val lines = input.lines.map(_.substringAfter(": ")).toSeq
    Input(lines.head, lines(1).toInt, lines(2).toInt)

case class Input(seed: String, start: Int, length: Int)
