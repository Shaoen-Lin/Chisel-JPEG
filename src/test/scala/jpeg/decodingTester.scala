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
            dut.io.in.valid.poke(false.B)
            dut.clock.step()

            val inputData = Seq(0, 5, 2, -3) 
            val inputLen = inputData.length

            dut.io.in.valid.poke(true.B)
            dut.io.in.bits.length.poke(inputLen.U)
            for((v, i) <- inputData.zipWithIndex) {
                dut.io.in.bits.data(i).poke(v.S)
            }
            
            dut.clock.step() 
            dut.io.in.valid.poke(false.B)

            var cycles = 0
            while (!dut.io.out.valid.peek().litToBoolean && cycles < 100) {
                dut.clock.step()
                cycles += 1
            }
            
            if (cycles >= 100) {
                fail(s"Timeout waiting for RLE output valid. (Waited $cycles cycles)")
            }

            dut.io.out.valid.expect(true.B)
            
            dut.io.out.bits(1).expect(5.S)
            dut.io.out.bits(2).expect(0.S)
            dut.io.out.bits(3).expect(0.S)
            dut.io.out.bits(4).expect(-3.S)
            
            println(s"RLE Decode Test Passed in $cycles cycles!")
        }
    }

    "DeltaChiselDecode" should "pass through DC values correctly (Hardware behavior update)" in {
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
            dut.io.in.bits.data(0).poke(-3.S) // Input -3
            dut.io.in.bits.data(5).poke(0.S)
            
            dut.clock.step()
            
            dut.io.out.bits(0).expect(-3.S) 

            // Block 3
            dut.io.in.bits.data(0).poke(5.S) // Input 5
            
            dut.clock.step()
            dut.io.out.bits(0).expect(5.S) 
            
            println("Delta Decode Test Passed!")
        }
    }
}