package jpeg

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Class to hold ZigZag Test functions
  */
class ZigZagChiselTest extends AnyFlatSpec with ChiselScalatestTester {
    /**
      * Performs ZigZag encoding test (FSM Based)
      *
      * @param data Input matrix to parse
      */
    def doZigZagChiselTest(data: Seq[Seq[Int]]): Unit = {
        val p = JPEGParams(8, 8, 0)
        test(new ZigZagChisel(p)).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
            // 1. Start in idle state and assert valid input
            dut.io.state.expect(ZigZagState.idle)
            dut.io.in.valid.poke(true.B)

            // 2. Load Input matrix 
            for (r <- 0 until p.numRows) {
                for (c <- 0 until p.numCols) {
                    dut.io.in.bits.matrixIn(r)(c).poke(data(r)(c).S)
                }
            }
            
            // 3. Step to transition to processing state
            dut.clock.step()
            dut.io.in.valid.poke(false.B)
            dut.io.state.expect(ZigZagState.processing)
            
            // 4. Wait for valid signal (FSM processing)
            // The logic takes approx 64 cycles, we poll until valid is high
            var cycleCount = 0
            while(!dut.io.zigzagOut.valid.peek().litToBoolean && cycleCount < 100) {
                dut.clock.step()
                cycleCount += 1
            }

            // 5. Verify Output against Scala Reference Model
            val jpegEncoder = new jpegEncode(false, List.empty, 0)
            val expected = jpegEncoder.zigzagParse(data)
            
            for(i <- 0 until expected.length){
                dut.io.zigzagOut.bits(i).expect(expected(i).S)
            }
            
            // Verify return to idle
            dut.io.state.expect(ZigZagState.idle)
        }
    }

    /**
      * Performs ZigZag decoding test (Pipeline/RegNext Based)
      *
      * @param data Input matrix to parse
      */
    def doInverseZigZagChiselTest(data: Seq[Int]): Unit = {
        val p = JPEGParams(8, 8, 0)
        // Note: No state check needed here as InverseZigZagChisel is not an FSM
        test(new InverseZigZagChisel(p)).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
            
            // 1. Prepare Data and assert valid
            dut.io.in.valid.poke(true.B)
            
            // Input 1d array 
            for(i <- 0 until data.length){
                dut.io.in.bits.zigzagIn(i).poke(data(i).S)
            }

            // 2. Step 1 cycle
            // Since the hardware uses RegNext, data appears after 1 clock cycle
            dut.clock.step()
            
            // 3. Clear Input (Optional, to prove it registered)
            dut.io.in.valid.poke(false.B)

            // 4. Check Output Valid
            dut.io.matrixOut.valid.expect(true.B)

            // 5. Verify Output Data against Scala Reference Model
            val jpegEncoder = new jpegEncode(false, List.empty, 0)
            val expected = jpegEncoder.zigzagDecode(data)
            for (r <- 0 until p.numRows) {
                for (c <- 0 until p.numRows) {
                    dut.io.matrixOut.bits(r)(c).expect(expected(r)(c).S)
                }
            }
        }
    }

    behavior of "ZigZagChisel"
    it should "zig zag encode ZigZagParseData.in8x8" in {
        val test = jpeg.ZigZagParseData.in8x8
        doZigZagChiselTest(test)
    }

    it should "zig zag encode QuantizationData.in2" in {
        val test = jpeg.QuantizationData.in2
        doZigZagChiselTest(test)
    }

    it should "zig zag encode QuantizationData.in3" in {
        val test = jpeg.QuantizationData.in3
        doZigZagChiselTest(test)
    }

    behavior of "InverseZigZagChisel"
    it should "zig zag decode out8x8" in {
        val test = jpeg.ZigZagParseData.out8x8
        doInverseZigZagChiselTest(test)
    }

    it should "zig zag decode QuantizationData.in2" in {
        val test = jpeg.QuantizationData.in2.flatten
        doInverseZigZagChiselTest(test)
    }

    it should "zig zag decode QuantizationData.in3" in {
        val test = jpeg.QuantizationData.in3.flatten
        doInverseZigZagChiselTest(test)
    }
}