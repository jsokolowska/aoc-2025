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

  def partTwo(): Unit = {
    val reversedMap = reverse(input().map(_.toArray).toArray)

    val it = reversedMap.iterator
    var elements = List.empty[Long]
    var result = 0L
    while(it.hasNext){
      val curr = it.next().toList
      if(!curr.mkString.isBlank){
        elements = elements.appended(curr.dropRight(1).mkString.trim.toLong)
        curr.last match {
          case '*' =>
            result = result + elements.product
            //println(s"Parts: [${elements.mkString(", ")}], operand: ${curr.last}, result: ${elements.product}")
          case '+' =>
            result = result + elements.sum
            //println(s"Parts: [${elements.mkString(", ")}], operand: ${curr.last}, result: ${elements.sum}")
          case _ => () //element already added to queue
        }
      }else{
        elements = List.empty[Long]
      }
    }

    println(result)
  }

  def reverse( arr: Array[Array[Char]] ): Array[Array[Char]] = {
    arr(0).indices.reverse.map(
      yIdx => {
        arr.indices.map(
          xIdx => {
            arr(xIdx)(yIdx)
          }
        ).toArray
      }
    ).toArray

  }

  partOne()
  partTwo()
}
