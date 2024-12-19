package aoc
package day15

import scala.annotation.tailrec

val dayNumber = "15"

@main def part1: Unit =
  println(part1(loadInput(dayNumber)))

@main def part2: Unit =
  println(part2(loadInput(dayNumber)))

def part1(input: String): String =
  val (wh, moves) = parseInput(input)
  moves.foldLeft(wh)(_.move(_)).gpsSum.toString

def part2(input: String): String =
  val (wh, moves) = parseInput(input)
  val res = moves.foldLeft(wh.widen)(_.moveWide(_))
  res.gpsSum.toString

type Pos = (Int, Int)
extension (pos: Pos)
  def +(dir: Dir): Pos = pos + dir.change
  def +(offset: Pos): Pos = (pos._1 + offset._1, pos._2 + offset._2)

enum Dir(val change: Pos):
  case Up extends Dir(0 -> -1)
  case Right extends Dir(1 -> 0)
  case Down extends Dir(0 -> 1)
  case Left extends Dir(-1 -> 0)
import Dir.*

type Warehouse = Array[String]
extension (grid: Array[String])
  def indices = for
    x <- grid.head.indices
    y <- grid.indices
  yield (x, y)

  def robot: Pos = indices.find((x, y) => grid(y)(x) == '@').get

  def getPos(pos: Pos): Char = grid(pos._2)(pos._1)
  def getPosLR(pos: Pos): (Char, Char, Char) =
    (getPos(pos + Left), getPos(pos), getPos(pos + Left))

  def updatedPos(pos: Pos, v: Char): Warehouse =
    grid.updated(pos._2, grid(pos._2).updated(pos._1, v))

  def move(dir: Dir): Warehouse =
    @tailrec def aux(cur: Pos, prevChar: Char, wh: Warehouse): Warehouse =
      getPos(cur) match
        case '#' => grid
        case '.' => wh.updatedPos(cur, prevChar)
        case c   => aux(cur + dir, c, wh.updatedPos(cur, prevChar))
    aux(robot + dir, '@', grid.updatedPos(robot, '.'))

  def gpsSum: Int =
    indices.collect {
      case (x, y) if grid(y)(x) == 'O' || grid(y)(x) == '[' => 100 * y + x
    }.sum

  def widen: Warehouse =
    grid.map(_.flatMap {
      case '#' => "##"
      case 'O' => "[]"
      case '.' => ".."
      case '@' => "@."
    })

  def moveWide(dir: Dir): Warehouse =
    dir match
      case Up | Down =>
        val moves = findMoves(dir)
        val clearedWh = moves.foldLeft(grid) { case (wh, (pos, _)) =>
          wh.updatedPos(pos, '.')
        }
        moves.foldLeft(clearedWh) { case (wh, (pos, c)) =>
          wh.updatedPos(pos + dir, c)
        }
      case Right | Left => move(dir)

  def findMoves(dir: Dir): Set[(Pos, Char)] =
    def aux(cur: Pos): Set[(Pos, Char)] =
      getPos(cur) match
        case '#' => Set(cur -> '#')
        case '.' => Set.empty
        case '[' =>
          Set((cur, '['), (cur + Right, ']'))
            ++ aux(cur + dir)
            ++ aux(cur + dir + Right)
        case ']' =>
          Set((cur + Left, '['), (cur, ']'))
            ++ aux(cur + dir + Left)
            ++ aux(cur + dir)
        case '@' => Set(cur -> '@') ++ aux(cur + dir)
    val moves = aux(robot)
    if moves.exists(_._2 == '#') then Set.empty
    else moves

def parseInput(input: String): (Warehouse, Array[Dir]) =
  val Array(wh, m) = input.split("\n\n")
  (
    wh.split("\n"),
    m.split("\n").flatten.map {
      case '^' => Up
      case '>' => Right
      case 'v' => Down
      case '<' => Left
    }
  )
