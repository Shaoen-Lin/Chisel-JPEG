package jpeg

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

class IDCTDebugTester extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "IDCT Debug Module"

  it should "compute correct IDCT for Block 0" in {
    test(new IDCTChisel).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
      dut.clock.setTimeout(0)

      // 模擬 Inverse Zigzag 的輸出 (Quantized Data)
      // 修改這裡：改用 DC=0 (代表沒有偏差，應該顯示底色灰色)
      val inputBlockQuantized = Seq(
        -10,   5,  -3,   1,   0,   0,   0,   0, // DC 偏暗，帶有低頻變化
          4,  -2,   1,   0,   0,   0,   0,   0,
         -2,   1,   0,   0,   0,   0,   0,   0,
          1,   0,   0,   0,   0,   0,   0,   0,
          0,   0,   0,   0,   0,   0,   0,   0,
          0,   0,   0,   0,   0,   0,   0,   0,
          0,   0,   0,   0,   0,   0,   0,   0,
          0,   0,   0,   0,   0,   0,   0,   0
      )
      
      // [手動 De-Quantization]
      // 假設 Quantization Table 的 DC 值是 16 (標準 JPEG)
      // 我們要把數值還原回原始係數大小，才能餵給 IDCT
      val inputBlockDequant = inputBlockQuantized.map { x => 
         if (x == -233) x * 16 else x * 11 // 簡單模擬，DC*16, AC*11...
      }

      println("\n=== Starting IDCT Unit Test ===")
      
      dut.io.in.valid.poke(true.B)
      
      // 使用 De-quantized 的數值餵給 IDCT
      for ((coeff, idx) <- inputBlockDequant.zipWithIndex) {
        val r = idx / 8
        val c = idx % 8
        dut.io.in.bits.matrixIn(r)(c).poke(coeff.S)
      }
      
      dut.clock.step(1)
      dut.io.in.valid.poke(false.B)

      // 等待輸出
      var cycles = 0
      var outputCaptured = false
      
      while (cycles < 50 && !outputCaptured) {
        if (dut.io.idctOut.valid.peek().litToBoolean) {
          println(s"IDCT Output Captured at cycle $cycles!")
          outputCaptured = true
          
          println("--- IDCT Output Values (Pixels) ---")
          for (r <- 0 until 8) {
            for (c <- 0 until 8) {
              val valOut = dut.io.idctOut.bits(r)(c).peek().litValue
              print(f"$valOut%4d ")
            }
            println()
          }
          println("--------------------------")
        }
        dut.clock.step(1)
        cycles += 1
      }
    }
  }
}