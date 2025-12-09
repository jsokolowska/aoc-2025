import scala.io.Source

object Day05 extends App {
  private def input() = Source
    .fromResource(s"${getClass.getSimpleName.take(5).toLowerCase}.txt")
    .getLines()

  def partOne(): Unit = {
    val f = input().indexWhere(_.isEmpty)
    val (fresh, available) = input().splitAt(f)
    val freshRanges = fresh.map(l => {
       l.split("-", 2).toList match {
         case rangeMin :: rangeMax :: Nil => (BigInt(rangeMin), BigInt(rangeMax.toLong))
       }
    }).toList

    val c = available.filterNot(_.isEmpty).map(_.toLong).count(
      ingredient => freshRanges.exists((rMin, rMax) => rMin <= ingredient && ingredient <= rMax)
    )
    println(c)
  }

  def partTwo(): Unit = {
    val f = input().indexWhere(_.isEmpty)
    val (fresh, available) = input().splitAt(f)
    val sortedRanges = fresh.map(l => {
      l.split("-", 2).toList match {
        case rangeMin :: rangeMax :: Nil => (BigInt(rangeMin) , BigInt(rangeMax))
      }
    }).toList.sortBy(pair => pair._1)

    var current = sortedRanges
    var next = combine(current)
    while(current.length != next.length){
      current = next
      next = combine(current)
    }

    val res = next.map{
      case (first,second)=> second - first + 1
    }.sum

    println(res)
  }

  def combine(ranges: List[(BigInt, BigInt)]): List[(BigInt, BigInt)] = {
    var idx = 0
    var result = List.empty[(BigInt, BigInt)]

    var currentItem = ranges(idx)

    while(idx < ranges.length - 1){
      val nextItem = ranges(idx+1)

      val combined = combine(currentItem, nextItem).toList
      if(combined.size == 1){
        currentItem = combined.head
      }else{
        //ranges were not combined so we can append the current element to list
        result = result.appended(combined.head)
        currentItem = combined(1)
      }
      idx = idx + 1
    }
    result.appended(currentItem)
  }


  def combine(range1: (BigInt, BigInt), range2: (BigInt, BigInt)): Iterable[(BigInt, BigInt)] = {
    if(range1._2 >= range2._1){
      val minStart = List(range1._1, range2._1).min
      val maxStart = List(range1._2, range2._2).max
      List((minStart, maxStart))
    }else{
      List(range1, range2)
    }
  }

  //partOne()
  partTwo()
}
