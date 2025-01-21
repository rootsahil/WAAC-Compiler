import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers.*

import wacc.*

class sample extends AnyFlatSpec {

    "add" should "add two numbers" in {
        13 + 15 shouldBe 28
    }

}