package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.{InputData, floodFill, pattern}

import java.util.regex.Pattern
import scala.collection.mutable

object Day05:
  def part1(input: InputData): Long =
    val instructions = parseInstructions(input)
    bleh(instructions, 0, 1).sum

  def part2(input: InputData): Long =
    val instructions = parseInstructions(input)
    floodFill(0L)(number => next(instructions, number).filter(_ < 10000))
      .sum

  private def parseInstructions(input: InputData): Set[Instruction] =
    val pattern = Pattern.compile("\\[(.+?)]")
    val instructions = mutable.Set[Instruction]()
    val matcher = pattern.matcher(input.whole)
    while matcher.find() do
      instructions += InputData.fromString(matcher.group(1)).wholeAs[Instruction]
    instructions.toSet

  private def bleh(instructions: Set[Instruction], number: Long, depth: Int): Set[Long] =
    next(instructions, number)
      .flatMap: nextNumber =>
        if depth == 3 then
          Set(nextNumber)
        else
          bleh(instructions, nextNumber, depth + 1)

  private def next(instructions: Set[Instruction], number: Long): Set[Long] =
    instructions.map:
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

  //  @pattern("[{}]")
  enum Instruction:
    @pattern("*{}") case Multiply(value: Int)
    @pattern("/{}") case Divide(value: Int)
    @pattern("{}->{}") case Replace(from: Int, to: Int)
    @pattern("{}") case Digit(value: Int)
    @pattern("oct") case Oct
    @pattern("bksp") case Backspace
