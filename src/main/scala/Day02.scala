import scala.io.Source

object Day02 extends App {

  private def solve(isInvalid: String => Boolean): Unit = {
    val res = Source.fromResource("day02.txt").getLines().mkString.split(",").flatMap(
      pair => {
        pair.split("-").toList match {
          case  firstId :: secondId :: Nil =>
            firstId.toLong.to(secondId.toLong).map{
              num => {
                if(isInvalid(num.toString)){
                  println(s"Invalid in range [$firstId-$secondId]: $num")
                  Some(num)
                }else{
                  None
                }
              }
            }
        }
      }
    ).flatten.sum

    println(res)
  }

  def isInvalidPartOne(id: String): Boolean = {
    if (id.length <= 1 || id.length %2 != 0) {
      return false
    }
    id
    val halfSize = id.length / 2
    id.take(halfSize) == id.drop(halfSize)
//    var i = 0
//    while(i < halfSize){
//      val prefix = id.take(i+1)
//      val prefLen = prefix.length
//      if(id.startsWith(prefix + prefix) ){
//        if(prefLen * 2 == id.length){
//          return true
//        }else{
//          if(isInvalid(id.drop(prefLen * 2))){
//            return true
//          }
//        }
//      }
//      i = i+1 //else try a bigger prefix
   // }
    //false
  }


  def partTwo(): Unit = {

  }

  def isInvalidPartTwo(id: String): Boolean = {
    def hasOnly(prefix: String, tested: String): Boolean = {
      if (tested.length % prefix.length == 0) {
        val counts = tested.length / prefix.length
        return tested == prefix * counts
      }
      false
    }
    if (id.length <= 1) {
      return false
    }
    val halfSize = id.length / 2

    var i = 0
    while (i < halfSize) {
      val prefix = id.take(i + 1)
      if(hasOnly(prefix, id)){
        return true
      }
      i = i + 1 //else try a bigger prefix
    }
    false
  }
  //solve(isInvalidPartOne)
  solve(isInvalidPartTwo)

}
