import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers.*

import wacc.*

class sample2 extends AnyFlatSpec {

    "sub" should "sub two numbers" in {
        13 - 15 shouldBe -2
    }

}