package cz.judas.jan.advent.year2026

import cz.judas.jan.advent.{InputData, Position, RelativePosition, UndirectedGraph, cartesianProduct, pattern, separatedBy}

import scala.collection.mutable

object Day06:
  def part1(input: InputData): Int =
    val graph = parseGraph(input)

    var remaining = graph
    while remaining.numNodes > 1 do
      remaining = remaining.filterNodes(remaining.neighborsOf(_).size == 4)
    remaining.nodes.iterator.next()

  def part2(input: InputData): String =
    val result = part2(input, 2026, Map(1 -> Position(47, 30), 2 -> Position(29, 59), 3 -> Position(56, 35)))
    s"${result.row},${result.column}"

  def part2(input: InputData, targetId: Int, locations: Map[Int, Position]): Position =
    val graph = parseGraph(input)

    val (firstNumber, firstLocation) = locations.iterator.drop(1).next()

    val remainingEdges = graph.nodes
        .flatMap(node => graph.neighborsOf(node).map(node -> _))
        .to(mutable.Set)
    val locationsByNumber = mutable.Map[Int, Position](firstNumber -> firstLocation)

    val secondNumber = graph.neighborsOf(firstNumber).head
    locationsByNumber.put(secondNumber, firstLocation + RelativePosition.DOWN)
    val toProcess = mutable.ArrayDeque((firstNumber, secondNumber))

    remainingEdges.remove((firstNumber, secondNumber))
    remainingEdges.remove((secondNumber, firstNumber))

    while toProcess.nonEmpty do
      val edge = toProcess.removeHead()
      val firstNeighbors = graph.neighborsOf(edge._1) - edge._2
      val secondNeighbors = graph.neighborsOf(edge._2) - edge._1
      val maybeParallelEdge = firstNeighbors.toSeq.cartesianProduct(secondNeighbors).find(remainingEdges.contains)
      if maybeParallelEdge.isDefined then
        val parallelEdge = maybeParallelEdge.get
        remainingEdges.remove(parallelEdge)
        toProcess.addOne(parallelEdge)
        toProcess.addOne((edge._1, parallelEdge._1))
        remainingEdges.remove((edge._1, parallelEdge._1))
        remainingEdges.remove((parallelEdge._1, edge._1))
        toProcess.addOne((parallelEdge._2, edge._2))
        remainingEdges.remove((edge._2, parallelEdge._2))
        remainingEdges.remove((parallelEdge._2, edge._2))
        val direction = (locationsByNumber(edge._2) - locationsByNumber(edge._1)).rotateRight
        locationsByNumber(parallelEdge._1) = locationsByNumber(edge._1) + direction
        locationsByNumber(parallelEdge._2) = locationsByNumber(edge._2) + direction

    if locations.forall((key, value) => locationsByNumber(key) == value) then
      locationsByNumber(targetId)
    else
      Position(0, 0)

  private def parseGraph(input: InputData): UndirectedGraph[Int] =
    UndirectedGraph.fromEdges(
      input.linesAs[LightConnections]
        .flatMap: connection =>
          connection.neighbors.map(connection.id -> _)
    )


@pattern("{}-{}")
case class LightConnections(id: Int, neighbors: Seq[Int] @separatedBy(","))