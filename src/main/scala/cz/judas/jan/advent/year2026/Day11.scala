package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.InputData

import java.util.regex.Pattern

object Day11:
  def part1(input: InputData): Long =
    val instructions = parseInput(input)
    instructions.foldLeft(2026L): (acc, instruction) =>
      val shouldBeDone = instruction.condition match
        case Some(condition) =>
          condition match
            case Condition.GreaterThan(number) => acc > number
            case Condition.LessThan(number) => acc < number
        case None => true

      if shouldBeDone then
        instruction.operation match
          case Operation.Add(number) => acc + number
          case Operation.Subtract(number) => number - acc
      else
        acc

  def part2(input: InputData): Long =
    val instructions = parseInput(input)
    instructions
      .foldLeft(Seq(Range(None, None) -> 1L)): (ranges, instruction) =>
        instruction.condition match
          case Some(condition) =>
            condition match
              case Condition.GreaterThan(number) =>
                val newRanges = ranges.flatMap: (range, count) =>
                  if range.right.exists(_ <= number) then
                    Seq(range -> count)
                  else if range.left.exists(_ > number) then
                    Seq(process(range -> count, instruction.operation))
                  else
                    Seq(Range(range.left, Some(number)) -> count, process(Range(Some(number + 1), range.right) -> count, instruction.operation))
                consolidate(newRanges)
              case Condition.LessThan(number) =>
                val newRanges = ranges.flatMap: (range, count) =>
                  if range.left.exists(_ >= number) then
                    Seq(range -> count)
                  else if range.right.exists(_ < number) then
                    Seq(process(range -> count, instruction.operation))
                  else
                    Seq(process(Range(range.left, Some(number - 1)) -> count, instruction.operation), Range(Some(number), range.right) -> count)
                consolidate(newRanges)
          case None =>
            ranges.map(rangeCount => process(rangeCount, instruction.operation))
      .map: (range, count) =>
        if range.contains(2026) then
          count
        else
          0L
      .sum

  private def parseInput(input: InputData): Seq[Instruction] =
    val regex = Pattern.compile("acc = (?:acc \\+ (-?[0-9]+)|(-?[0-9]+) - acc)(?: if acc ([<>]) (-?[0-9]+))?")
    input.lines
      .map: line =>
        val matcher = regex.matcher(line)
        matcher.matches()
        val operation = if matcher.group(1) != null then
          Operation.Add(matcher.group(1).toLong)
        else
          Operation.Subtract(matcher.group(2).toLong)

        val condition = if matcher.group(3) != null then
          val number = matcher.group(4).toLong
          if matcher.group(3) == ">" then
            Some(Condition.GreaterThan(number))
          else
            Some(Condition.LessThan(number))
        else
          None

        Instruction(operation, condition)
      .toSeq

  private def process(rangeCount: (Range, Long), operation: Operation): (Range, Long) =
    val (range, count) = rangeCount
    operation match
      case Operation.Add(number) =>
        range.offsetBy(number) -> count
      case Operation.Subtract(number) =>
        range.invert.offsetBy(number) -> count

  private def consolidate(ranges: Seq[(Range, Long)]): Seq[(Range, Long)] =
    ranges
      .groupBy(_._1)
      .map((range, rangeCounts) => range -> rangeCounts.map(_._2).sum)
      .toSeq

case class Instruction(
  operation: Operation,
  condition: Option[Condition],
)

enum Operation:
  case Add(number: Long)
  case Subtract(number: Long)

enum Condition:
  case GreaterThan(number: Long)
  case LessThan(number: Long)

case class Range(left: Option[Long], right: Option[Long]):
  def offsetBy(number: Long): Range =
    Range(left.map(_ + number), right.map(_ + number))

  def invert: Range =
    Range(right.map(-_), left.map(-_))

  def contains(number: Long): Boolean =
    left.forall(_ <= number) && right.forall(_ >= number)
