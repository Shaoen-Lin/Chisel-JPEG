// package jpeg

// import chisel3._
// import chiseltest._
// import org.scalatest.flatspec.AnyFlatSpec

// class IDCTDebugTester extends AnyFlatSpec with ChiselScalatestTester {
//   behavior of "IDCT Debug Module"

//   it should "compute correct IDCT for Block 0" in {
//     test(new IDCTChisel).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
//       dut.clock.setTimeout(0)

//       val inputBlockQuantized = Seq(
//         -10,   5,  -3,   1,   0,   0,   0,   0,
//           4,  -2,   1,   0,   0,   0,   0,   0,
//          -2,   1,   0,   0,   0,   0,   0,   0,
//           1,   0,   0,   0,   0,   0,   0,   0,
//           0,   0,   0,   0,   0,   0,   0,   0,
//           0,   0,   0,   0,   0,   0,   0,   0,
//           0,   0,   0,   0,   0,   0,   0,   0,
//           0,   0,   0,   0,   0,   0,   0,   0
//       )
      
//       val inputBlockDequant = inputBlockQuantized.map { x => 
//          if (x == -233) x * 16 else x * 11 
//       }

//       println("\n=== Starting IDCT Unit Test ===")
      
//       dut.io.in.valid.poke(true.B)
      
//       for ((coeff, idx) <- inputBlockDequant.zipWithIndex) {
//         val r = idx / 8
//         val c = idx % 8
//         dut.io.in.bits.matrixIn(r)(c).poke(coeff.S)
//       }
      
//       dut.clock.step(1)
//       dut.io.in.valid.poke(false.B)

//       var cycles = 0
//       var outputCaptured = false
      
//       while (cycles < 50 && !outputCaptured) {
//         if (dut.io.idctOut.valid.peek().litToBoolean) {
//           println(s"IDCT Output Captured at cycle $cycles!")
//           outputCaptured = true
          
//           println("--- IDCT Output Values (Pixels) ---")
//           for (r <- 0 until 8) {
//             for (c <- 0 until 8) {
//               val valOut = dut.io.idctOut.bits(r)(c).peek().litValue
//               print(f"$valOut%4d ")
//             }
//             println()
//           }
//           println("--------------------------")
//         }
//         dut.clock.step(1)
//         cycles += 1
//       }
//     }
//   }
// }