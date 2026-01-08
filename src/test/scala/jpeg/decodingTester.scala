package jpeg

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import scala.language.experimental

class DecodingChiselTest extends AnyFlatSpec with ChiselScalatestTester {
    
    val p = JPEGParams(8, 8, 0)

    "RLEChiselDecode" should "decode (Run, Val) pairs correctly" in {
        test(new RLEChiselDecode(p)).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
            // 1. 初始化
            dut.io.in.valid.poke(false.B)
            dut.clock.step()

            // 2. 準備測試資料: (Run=0, Val=5), (Run=2, Val=-3)
            val inputData = Seq(0, 5, 2, -3) 
            val inputLen = inputData.length

            // 3. 送入資料
            dut.io.in.valid.poke(true.B)
            dut.io.in.bits.length.poke(inputLen.U)
            for((v, i) <- inputData.zipWithIndex) {
                dut.io.in.bits.data(i).poke(v.S)
            }
            
            dut.clock.step() 
            dut.io.in.valid.poke(false.B) // Input Valid 拉低

            // 4. --- 關鍵修正: 使用 Polling 等待 Valid 訊號 ---
            // 不要用 dut.clock.step(10)，改用這個：
            var cycles = 0
            while (!dut.io.out.valid.peek().litToBoolean && cycles < 100) {
                dut.clock.step()
                cycles += 1
            }
            
            // 5. 檢查是否 Timeout
            if (cycles >= 100) {
                fail(s"Timeout waiting for RLE output valid. (Waited $cycles cycles)")
            }

            // 6. 驗證內容 (這時候 valid 還是 High)
            dut.io.out.valid.expect(true.B)
            
            // 預期輸出: [0, 5, 0, 0, -3, 0...]
            dut.io.out.bits(1).expect(5.S)
            dut.io.out.bits(2).expect(0.S)
            dut.io.out.bits(3).expect(0.S)
            dut.io.out.bits(4).expect(-3.S)
            
            println(s"RLE Decode Test Passed in $cycles cycles!")
        }
    }

    "DeltaChiselDecode" should "accumulate DC values correctly" in {
        test(new DeltaChiselDecode(p)).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
            // Block 1
            dut.io.in.valid.poke(true.B)
            dut.io.in.bits.data(0).poke(10.S)
            dut.io.in.bits.data(5).poke(99.S) 
            
            dut.clock.step()
            
            dut.io.out.valid.expect(true.B)
            dut.io.out.bits(0).expect(10.S)
            dut.io.out.bits(5).expect(99.S)

            // Block 2
            dut.io.in.bits.data(0).poke(-3.S)
            dut.io.in.bits.data(5).poke(0.S)
            
            dut.clock.step()
            
            dut.io.out.bits(0).expect(7.S) // 10 + (-3) = 7

            // Block 3
            dut.io.in.bits.data(0).poke(5.S)
            
            dut.clock.step()
            dut.io.out.bits(0).expect(12.S) // 7 + 5 = 12
            
            println("Delta Decode Test Passed!")
        }
    }
}