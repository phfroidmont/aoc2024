package aoc
package day14

val dayNumber = "14"

@main def part1: Unit =
  println(part1(loadInput(dayNumber)))

@main def part2: Unit =
  println(part2(loadInput(dayNumber)))

def part1(input: String): String =
  val robots = parseInput(input)
  Room(robots, width = 101, height = 103).atTime(100).safetyFactor.toString

def part2(input: String): String =
  val robots = parseInput(input)
  val initialRoom = Room(robots, width = 101, height = 103)
  for (seconds, room) <- initialRoom.atLikelyEasterEgg do
    println(room.show)
    println(seconds)
  ""

case class Room(robots: List[Robot], width: Int, height: Int):
  def atTime(s: Int): Room =
    this.copy(robots.map(_.atTime(s, width, height)))

  def safetyFactor: Long =
    robots
      .filterNot(r => r.x == width / 2 || r.y == height / 2)
      .groupBy(r => (r.x < width / 2, r.y < height / 2))
      .values
      .map(_.size.toLong)
      .product

  def atLikelyEasterEgg: Iterator[(Int, Room)] =
    Iterator
      .from(1)
      .map(t => t -> atTime(t))
      .filter(_._2.robots.groupBy(r => (r.x, r.y)).values.forall(_.length <= 1))

  def show: String =
    (
      for x <- (0 until width)
      yield (
        for y <- (0 until height)
        yield robots.count(r => r.x == x && r.y == y) match
          case 0 => ' '
          case _ => '#'
      ).mkString
    ).mkString("\n")

case class Robot(x: Int, y: Int, vx: Int, vy: Int):
  def atTime(s: Int, width: Int, height: Int): Robot =
    val nx = (x + vx * s) % width
    val ny = (y + vy * s) % height
    Robot(
      x = if nx < 0 then width + nx else nx,
      y = if ny < 0 then height + ny else ny,
      vx = vx,
      vy = vy
    )

def parseInput(input: String): List[Robot] =
  object i:
    def unapply(s: String): Option[Int] = s.toIntOption
  input
    .split("\n")
    .map { case s"p=${i(x)},${i(y)} v=${i(vx)},${i(vy)}" =>
      Robot(x, y, vx, vy)
    }
    .toList
