import scala.io.Source

object Day06 extends App {
  private def input() = Source
    .fromResource(s"${getClass.getSimpleName.take(5).toLowerCase}.txt")
    .getLines()

  def partOne(): Unit = {
    val map = input().map(line => line.trim.split("\\s+")).toArray


    val remapped = map(0).indices.map(
      idx => map.map(l => l(idx))
    ).map(
      problem =>
        problem.last match {
          case "+" => problem.dropRight(1).map(BigInt(_)).sum
          case "*" => problem.dropRight(1).map(BigInt(_)).fold(BigInt("1"))((cum, next) => cum * next)
        }
    )
    println(remapped.sum)
  }


  partOne()
}
