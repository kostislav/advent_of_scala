package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.{InputData, pattern}

import java.util.regex.Pattern
import scala.collection.mutable

object Day05:
  def part1(input: InputData): Long =
    val instructions = parseInstructions(input)
    bleh(instructions, 0, 1, 3).sum

  def part2(input: InputData): Long =
    val instructions = parseInstructions(input)
    val visited = mutable.Set[Long]()
    val toVisit = mutable.Set(0L)
    while toVisit.nonEmpty do
      val number = toVisit.iterator.next()
      visited += number
      toVisit -= number
      toVisit ++= bleh(instructions, number, 1, 1).filter(_ < 10000) -- visited

    visited.sum

  private def parseInstructions(input: InputData): Set[Instruction] =
    val pattern = Pattern.compile("\\[(.+?)]")
    val instructions = mutable.Set[Instruction]()
    val matcher = pattern.matcher(input.whole)
    while matcher.find() do
      instructions += InputData.fromString(matcher.group(1)).wholeAs[Instruction]
    instructions.toSet

  private def bleh(instructions: Set[Instruction], number: Long, depth: Int, maxDepth: Int): Set[Long] =
    instructions.flatMap: instruction =>
      val nextNumber = instruction match
        case Instruction.Digit(value) =>
          number * 10 + value
        case Instruction.Multiply(value) =>
          number * value
        case Instruction.Divide(value) =>
          number / value
        case Instruction.Replace(from, to) =>
          number.toString.replace(from.toString, to.toString).toLong
        case Instruction.Oct =>
          java.lang.Long.toString(number, 8).toLong
        case Instruction.Backspace =>
          number / 10
      if depth == maxDepth then
        Set(nextNumber)
      else
        bleh(instructions, nextNumber, depth + 1, maxDepth)


  //  @pattern("[{}]")
  enum Instruction:
    @pattern("*{}") case Multiply(value: Int)
    @pattern("/{}") case Divide(value: Int)
    @pattern("{}->{}") case Replace(from: Int, to: Int)
    @pattern("{}") case Digit(value: Int)
    @pattern("oct") case Oct
    @pattern("bksp") case Backspace
