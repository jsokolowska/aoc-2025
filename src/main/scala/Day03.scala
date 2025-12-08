import scala.io.Source

object Day03 extends App {

  private def partOne(): Unit = {
    val res = Source
      .fromResource("day03.txt")
      .getLines()
      .map(line => BigInt(maxJoltageWithO(line, 2)))
      .sum
    println(res)
  }

  private def partTwo(): Unit = {
    val res = Source
      .fromResource("day03.txt")
      .getLines()
      .map(line => BigInt(maxJoltageWithO(line, 12)))
      .sum

    println(res)
  }

  private def maxJoltageWithO(input: String, length: Int): String = {
    if (input.length == length) { //if length matches return full string
      input
    } else if (length == 1) {
      input.max.toString
    } else {
      //drop length-1 characters from right to locate first num
      val max = input.take(input.length - length + 1).max
      val maxIdx = input.indexOf(max)
      max + maxJoltageWithO(input.drop(maxIdx + 1), length - 1)
    }
  }

  partOne()
  partTwo()
}
