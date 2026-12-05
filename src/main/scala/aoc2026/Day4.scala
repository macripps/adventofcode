package aoc2026

import aoc.NewDay

class Day4 extends NewDay(2026, 4) {

  part(1) {
    test("rgbrgbrgbr" -> 3)
    test("?rv" -> 2)
    test("o??v???y" -> 5)
    test("??bg?v??" -> 4)
    test("??b?????" -> 1)
    test("???" -> 1)
    execute { barcodes =>
      barcodes.map { barcode =>
        (1 to barcode.length).find { offset =>
          val offsetProg = barcode.take(offset).toArray
          val overlay = barcode.drop(offset).grouped(offset).toArray
          overlay.forall { p =>
            (0 until Math.min(offset, p.length)).forall { p2 =>
              if (offsetProg(p2) == '?' && p(p2) != '?') {
                offsetProg(p2) = p(p2)
              }
              p(p2) == '?' || offsetProg(p2) == '?' || p(p2) == offsetProg(p2)
            }
          }
        }.get
      }.sum
    }
  }

  part(2) {
    test("rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r" -> 16)
    execute { progs =>
      val barcode = progs.mkString
      (1 to barcode.length).find { offset =>
        val offsetProg = barcode.take(offset).toArray
        val overlay = barcode.drop(offset).grouped(offset).toArray
        overlay.forall { p =>
          (0 until Math.min(offset, p.length)).forall { p2 =>
            if (offsetProg(p2) == '?' && p(p2) != '?') {
              offsetProg(p2) = p(p2)
            }
            p(p2) == '?' || offsetProg(p2) == '?' || p(p2) == offsetProg(p2)
          }
        }
      }.get
    }
  }
}

object Day4Main extends Day4
