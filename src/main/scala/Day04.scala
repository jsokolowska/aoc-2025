import scala.io.Source

object Day04 extends App {
  private def partOne(): Unit = {
    val paperRoll = '@'
    val paperRollMap = Source
      .fromResource(s"${getClass.getSimpleName.take(5).toLowerCase}.txt")
      .getLines()
      .map(l => l.toArray)
      .toArray

    val maxX = paperRollMap.length
    val maxY = paperRollMap(0).length

    def legal(xIdx: Int, yIdx: Int): Option[(Int, Int)] = {
      if (paperRollMap(xIdx)(yIdx) != paperRoll) {
        return None
      }
      val neighbourRollsCount =
        generateNeighbours(xIdx, yIdx, maxX, maxY).count((xPos, yPos) =>
          paperRollMap(xPos)(yPos) == paperRoll
        )
      if (neighbourRollsCount < 4) {
        Some((xIdx, yIdx))
      } else {
        None
      }
    }

    val res = paperRollMap.zipWithIndex.flatMap((line, xIdx) => {
      val a = line.zipWithIndex.flatMap((_, yIdx) => legal(xIdx, yIdx)).toList
      a
    })

    println(res.length)
    //print(paperRollMap, res.toList)
  }

  private def print(
      map: Array[Array[Char]],
      specialPos: List[(Int, Int)],
      specialChar: Char = 'x'
  ): Unit = {
    map.zipWithIndex.foreach((line, xIdx) => {
      val l = line.zipWithIndex.map((elem, yIdx) => {
        if (specialPos.contains((xIdx, yIdx))) {
          specialChar
        } else {
          map(xIdx)(yIdx)
        }
      })
      println(String(l))
    })
  }

  private def generateNeighbours(x: Int, y: Int, maxX: Int, maxY: Int) =
    List(
      (x - 1, y - 1),
      (x, y - 1),
      (x + 1, y - 1),
      (x - 1, y),
      (x + 1, y),
      (x - 1, y + 1),
      (x, y + 1),
      (x + 1, y + 1)
    ).filter(p => p._1 >= 0 && p._1 < maxX && p._2 >= 0 && p._2 < maxY).toList

  partOne()
}
