import org.scalatest.funspec.AnyFunSpec
import org.scalatest.prop.TableDrivenPropertyChecks

class Day02Test extends AnyFunSpec with TableDrivenPropertyChecks {

  val cases = Table(
    ("elem", "is"),
    ("111", true),
   // ("121212", true),
   // ("123412341234", true),
    ("123123123", true)
  )

  forAll(cases) { (e, res) =>
    {
      it(s"shouldBeValid - $e") {
        assert(Day02.isInvalidPartTwo(e) == res)
      }
    }
  }
}
