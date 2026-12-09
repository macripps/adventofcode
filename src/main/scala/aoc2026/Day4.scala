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
        var clash: Option[(Int, Int)] = None // (column, row of the folded barcode)
        val fits = overlay.zipWithIndex.forall { case (p, row) =>
          (0 until Math.min(offset, p.length)).forall { p2 =>
            if (offsetProg(p2) == '?' && p(p2) != '?') {
              offsetProg(p2) = p(p2)
            }
            val ok = p(p2) == '?' || offsetProg(p2) == '?' || p(p2) == offsetProg(p2)
            if (!ok) clash = Some((p2, row + 1))
            ok
          }
        }
        // Merged pattern, a gap, then the barcode folded at this width: up to just
        // past the clash, or all of it once a period fits. Unknowns drawn as dots.
        val folded = barcode.grouped(offset).toSeq
        viz.lines((offsetProg.mkString +: "" +: clash.fold(folded)(c => folded.take(c._2 + 4))).map(_.replace('?', '.')),
          label = clash.fold(s"period $offset fits")(c => s"period $offset: clash in column ${c._1}, row ${c._2}"),
          highlight = clash.toSeq.flatMap { case (c, r) => Seq((c, 0), (c, r + 2)) })
        fits
      }.get
    }
  }
}

object Day4Main extends Day4
