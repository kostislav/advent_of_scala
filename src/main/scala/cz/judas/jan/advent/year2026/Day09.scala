package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.{InputData, Position, RelativePosition, floodFill}
import cz.judas.jan.advent.year2026.Tile

import scala.collection.mutable

object Day09:
  private val pipesByDirections = Pipe.values.map(pipe => pipe.directions -> pipe).toMap

  def part1(input: InputData): Long =
    val mainboard = parseInput(input).to(mutable.Map)

    deduce(mainboard)

    score(mainboard.toMap)

  def part2(input: InputData): Long =
    val mainboard = parseInput(input).to(mutable.Map)

    while mainboard.exists(_._2 == Tile.Damaged) do
      deduce(mainboard)

      val missing = mainboard.filter(_._2 == Tile.Damaged)
      if missing.nonEmpty then
        missing.keys.foreach: pos =>
  //        TODO dedup
          val neighborConnections = RelativePosition.horizontalDirections
            .map(dir => dir -> isConnected(mainboard.getOrElse(pos + dir, Tile.Obstruction), dir))
            .toMap

          val connectedNeighbors = neighborConnections.filter(_._2.contains(true)).keys.toSet
          if connectedNeighbors.size == 1 then
            val connectedNeighbor = connectedNeighbors.head
            val circuit = floodFill(pos + connectedNeighbor): x =>
              RelativePosition.horizontalDirections
                .filter(dir => isConnected(mainboard.getOrElse(x + dir, Tile.Obstruction), dir).contains(true))
                .map(x + _)
            val options = neighborConnections.filter(_._2.isEmpty).keys.toSet
            if options.size == 2 then
              val invalidOption = options.find: option =>
                RelativePosition.horizontalDirections
                  .exists: dir =>
                    val neighbor = pos + option + dir
                    isConnected(mainboard.getOrElse(neighbor, Tile.Obstruction), dir).contains(true) && circuit.contains(neighbor)

              if invalidOption.isDefined then
                val validOption = (options -- invalidOption).head
                mainboard.put(pos, Tile.Known(pipesByDirections(Set(connectedNeighbor, validOption))))

    score(mainboard.toMap)

  private def deduce(mainboard: mutable.Map[Position, Tile]): Unit =
    var toDo = mainboard.filter(_._2 == Tile.Damaged).keys

    while toDo.nonEmpty do
      val newToDo = mutable.Set[Position]()
      toDo.foreach: pos =>
        val neighborConnections = RelativePosition.horizontalDirections
          .map(dir => dir -> isConnected(mainboard.getOrElse(pos + dir, Tile.Obstruction), dir))
          .toMap

        val notConnectedNeighbors = neighborConnections.filter(_._2.contains(false)).keys.toSet
        val connectedNeighbors = neighborConnections.filter(_._2.contains(true)).keys.toSet
        if notConnectedNeighbors.size == 2 then
          val otherNeighbors = RelativePosition.horizontalDirections.filterNot(notConnectedNeighbors.contains).toSet
          mainboard.put(pos, Tile.Known(pipesByDirections(otherNeighbors)))
          newToDo ++= otherNeighbors.map(pos + _)
        else if connectedNeighbors.size == 2 then
          val otherNeighbors = RelativePosition.horizontalDirections.filterNot(connectedNeighbors.contains).toSet
          mainboard.put(pos, Tile.Known(pipesByDirections(connectedNeighbors)))
          newToDo ++= otherNeighbors.map(pos + _)

        toDo = newToDo.filter: pos =>
          mainboard.getOrElse(pos, Tile.Obstruction) match
            case Tile.Damaged => true
            case _ => false

  private def parseInput(input: InputData): Map[Position, Tile] =
    input.asArray2d
      .entries
      .map: (pos, c) =>
        val tile = c match
          case '#' => Tile.Obstruction
          case '.' => Tile.Damaged
          case _ => Tile.Known(
            c match
              case '|' => Pipe.UpDown
              case '-' => Pipe.LeftRight
              case 'F' => Pipe.DownRight
              case '7' => Pipe.DownLeft
              case 'L' => Pipe.UpRight
              case 'J' => Pipe.UpLeft
          )
        pos -> tile
      .toMap

  private def score(mainboard: Map[Position, Tile]): Long =
    mainboard
      .map: (pos, tile) =>
        val positionFactor = 1 + pos.row + 1000 * pos.column
        val basePrintTime = tile match
          case Tile.Known(tile) =>
            tile match
              case Pipe.UpDown => 2
              case Pipe.LeftRight => 3
              case Pipe.DownRight => 5
              case Pipe.DownLeft => 7
              case Pipe.UpRight => 11
              case Pipe.UpLeft => 13
          case _ => 0
        positionFactor.toLong * basePrintTime
      .sum

  private def isConnected(tile: Tile, comingFrom: RelativePosition): Option[Boolean] =
    tile match
      case Tile.Obstruction => Some(false)
      case Tile.Damaged => None
      case Tile.Known(pipe) => Some(pipe.directions.contains(-comingFrom))

enum Tile:
  case Obstruction
  case Damaged
  case Known(pipe: Pipe)

enum Pipe(val directions: Set[RelativePosition]):
  case UpDown extends Pipe(Set(RelativePosition.UP, RelativePosition.DOWN))
  case LeftRight extends Pipe(Set(RelativePosition.LEFT, RelativePosition.RIGHT))
  case DownRight extends Pipe(Set(RelativePosition.DOWN, RelativePosition.RIGHT))
  case DownLeft extends Pipe(Set(RelativePosition.DOWN, RelativePosition.LEFT))
  case UpRight extends Pipe(Set(RelativePosition.UP, RelativePosition.RIGHT))
  case UpLeft extends Pipe(Set(RelativePosition.UP, RelativePosition.LEFT))
