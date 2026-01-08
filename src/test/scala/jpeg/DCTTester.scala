package jpeg

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import scala.math._

class DCTChiselTest extends AnyFlatSpec with ChiselScalatestTester {

  /**
    * 標準 AAN Post-Scaling Factor
    */
  def getAANScaleFactor(k: Int): Double = {
    if (k == 0) 1.0 / (2.0 * sqrt(2.0))
    else 1.0 / (4.0 * cos(k * Pi / 16.0))
  }

  /**
    * 計算硬體與軟體 Golden Model 之間的比例關係
    */
  def getRatio(u: Int, v: Int): Double = {
    val alphaU = if (u == 0) floor((1.0 / sqrt(2)) * 100) else 100
    val alphaV = if (v == 0) floor((1.0 / sqrt(2)) * 100) else 100
    val sw_gain_rel_sum = (alphaU * alphaV / 4.0) * 100.0

    val cu = if (u == 0) 1.0 / sqrt(2) else 1.0
    val cv = if (v == 0) 1.0 / sqrt(2) else 1.0
    val std_factor = (cu * cv) / 4.0

    val sw_gain_rel_std = sw_gain_rel_sum / std_factor

    sw_gain_rel_std * getAANScaleFactor(u) * getAANScaleFactor(v)
  }

  /**
    * 執行 2D DCT 硬體測試核心邏輯
    */
  def doDCTChiselTest(data: Seq[Seq[Int]]): Unit = {
    test(new DCTChisel) { dut =>
      val jpegEncoder = new jpegEncode(false, List.empty, 0)
      val expectedDoubles: Seq[Seq[Double]] = jpegEncoder.DCT(data)

      // 1. 輸入矩陣資料
      dut.io.in.valid.poke(true.B)
      for (i <- 0 until 8) {
        for (j <- 0 until 8) {
          dut.io.in.bits.matrixIn(i)(j).poke(data(i)(j).S)
        }
      }

      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      // 2. 等待運算完成 (FSM 狀態機跳轉)
      var cycles = 0
      val timeout = 100
      while (!dut.io.dctOut.valid.peek().litToBoolean && cycles < timeout) {
        dut.clock.step()
        cycles += 1
      }

      if (cycles >= timeout) {
        fail(f"Timeout: Valid signal never went high after $timeout cycles!")
      }

      dut.io.dctOut.valid.expect(true.B)

      // 3. 驗證輸出結果
      var errors = 0
      for (i <- 0 until 8) {
        for (j <- 0 until 8) {
          val hwVal = dut.io.dctOut.bits(i)(j).peek().litValue.toInt

          /**
            * [座標對應修正]
            * SW(j)(i) 對應 HW(i)(j) 的轉置關係
            */
          val swRow = j
          val swCol = i

          val swValRaw = expectedDoubles(swRow)(swCol)
          val ratio = getRatio(swRow, swCol)

          // 計算預期硬體整數值
          val expectedHWDouble = swValRaw / ratio
          val expectedHW = round(expectedHWDouble).toInt

          val diff = abs(hwVal - expectedHW)

          /**
            * [容忍度設定]
            * 絕對誤差 18，或相對誤差 5%
            */
          val tolerance = max(18, abs(expectedHW) * 0.05).toInt

          if (diff > tolerance) {
            println(
              f"[FAIL] Pos($i, $j) [Match SW($swRow, $swCol)]: " +
                f"HW=$hwVal, SW_Raw=$swValRaw%.1f, ExpHW=$expectedHW, Diff=$diff (Tol=$tolerance)"
            )
            errors += 1
          }
        }
      }

      if (errors > 0) {
        fail(f"Test Failed: Found $errors mismatches in the block.")
      }
    }
  }

  // --- 測試案例定義 ---
  behavior of "DCTChisel"

  it should "compute DCT correctly for in1" in { doDCTChiselTest(DCTData.in1) }
  it should "compute DCT correctly for in2" in { doDCTChiselTest(DCTData.in2) }
  it should "compute DCT correctly for in3" in { doDCTChiselTest(DCTData.in3) }
  it should "compute DCT correctly for in4" in { doDCTChiselTest(DCTData.in4) }
  it should "compute DCT correctly for in5" in { doDCTChiselTest(DCTData.in5) }
  it should "compute DCT correctly for in6" in { doDCTChiselTest(DCTData.in6) }
  it should "compute DCT correctly for in7" in { doDCTChiselTest(DCTData.in7) }
  it should "compute DCT correctly for in8" in { doDCTChiselTest(DCTData.in8) }
}
