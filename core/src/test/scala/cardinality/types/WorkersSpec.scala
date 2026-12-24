package cardinality.types

import org.specs2.mutable.Specification

class WorkersSpec extends Specification {

  private val items = (1 to 1000).toList

  "work shared between threads" >> {
    "keeps the order of the items" >> {
      Workers.map(items)(() => ())((_, i) => i * 2) === items.map(_ * 2)
    }
    "gives each thread a state of its own" >> {
      val threads =
        Workers.map(items)(() => Thread.currentThread)((own, _) => own eq Thread.currentThread)
      threads.forall(identity) must beTrue
    }
    "throws the failure of an item" >> {
      Workers.map(items)(() => ())((_, i) => if (i == 500) sys.error("item 500") else i) must
        throwA[RuntimeException]("item 500")
    }
    "runs on the caller's thread where the items are few" >> {
      Workers.map(List(1, 2))(() => ())((_, _) => Thread.currentThread) ===
        List.fill(2)(Thread.currentThread)
    }
  }

}
