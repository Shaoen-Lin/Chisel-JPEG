package jpeg

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import scala.language.experimental


class EncodingChiselTest extends AnyFlatSpec with ChiselScalatestTester {

    def calculateExpectedRLE(data: Seq[Int]): (Seq[Int], Int) = {
        var result = Seq[Int]()
        var run = 0
        
        // JPEG RLE works on AC coefficients (Index 1 to 63)
        for (i <- 1 until 64) {
            val value = data(i)
            if (value == 0) {
                run += 1
            } else {
                // Found a non-zero value, emit pair
                result = result :+ run :+ value
                run = 0
            }
        }

        (result, result.length)
    }

    /**
      * Performs RLE Test
      * * @param data Data to encode
      */
    def doRLEChiselEncodeTest(data: Seq[Int]): Unit = {
        val p = JPEGParams(8, 8, 0)
        test(new RLEChiselEncode(p)).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
            // tests initial state
            dut.io.in.valid.poke(true.B)
            dut.io.state.expect(EncodingState.idle)
            dut.io.out.valid.expect(false.B)
            dut.io.length.valid.expect(false.B)

            // load data in
            for (i <- 0 until p.totalElements) {
                dut.io.in.bits.data(i).poke(data(i).S)
            }

            // should be in encoding after one cycle
            dut.clock.step()
            dut.io.in.valid.poke(false.B)
            dut.io.state.expect(EncodingState.encode)

            // Polling for valid
            var cycleCount = 0
            var lengthValidSeen = false
            var lengthCaptured = 0

            while(!dut.io.out.valid.peek().litToBoolean && cycleCount < 200) {
                // Capture length if valid asserts early
                if (dut.io.length.valid.peek().litToBoolean) {
                    lengthValidSeen = true
                    lengthCaptured = dut.io.length.bits.peek().litValue.toInt
                }
                dut.clock.step()
                cycleCount += 1
            }

            if (cycleCount >= 200) {
                 fail("Timeout waiting for RLE Valid signal")
            }

            // Capture length if it asserts now
            if (dut.io.length.valid.peek().litToBoolean) {
                lengthValidSeen = true
                lengthCaptured = dut.io.length.bits.peek().litValue.toInt
            }
            
            dut.io.out.valid.expect(true.B)
            assert(lengthValidSeen, "io.length.valid was never asserted!")
            
            // --- Logic Update: Use Local Reference Model ---
            val (expectedData, expectedLen) = calculateExpectedRLE(data)
            
            assert(lengthCaptured == expectedLen, s"Length mismatch: Hardware $lengthCaptured != Expected $expectedLen")
            
            // Verify Data
            for(i <- 0 until expectedLen){
                dut.io.out.bits(i).expect(expectedData(i).S)
            }

            // return to idle
            dut.clock.step()
            dut.io.state.expect(EncodingState.idle)
        }
    }

    /**
      * Performs Delta Encoding Tests
      *
      * @param data Data to encode
      */
    def doDeltaChiselEncodeTest(data: Seq[Int]): Unit = {
        val p = JPEGParams(8, 8, 0)
        test(new DeltaChiselEncode(p)).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
            // tests initial state
            dut.io.in.valid.poke(true.B)
            dut.io.state.expect(EncodingState.idle) 

            // load data in
            for (i <- 0 until p.totalElements) {
                dut.io.in.bits.data(i).poke(data(i).S)
            }

            // should be in encoding after one cycle
            dut.clock.step()
            dut.io.in.valid.poke(false.B)
            dut.io.state.expect(EncodingState.encode)

            // Polling for valid
            var cycleCount = 0
            while(!dut.io.out.valid.peek().litToBoolean && cycleCount < 100) {
                dut.clock.step()
                cycleCount += 1
            }
             
            if (cycleCount >= 100) {
                 fail("Timeout waiting for Delta Valid signal")
            }
            
            dut.io.out.valid.expect(true.B)

            val expectedDC = data(0) - 0 
            
            dut.io.out.bits(0).expect(expectedDC.S)
            
            for( i <- 1 until p.totalElements){
                dut.io.out.bits(i).expect(data(i).S)
            }
            
            // return to idle
            dut.clock.step()
            dut.io.state.expect(EncodingState.idle)
        }
    }

    behavior of "RLEChiselEncode"
    it should "encode 5:3, 6:2..." in {
        val test = Seq(
            5, 5, 5, 6, 6, 7, 7, 7, 7, 7, 8, 8, 8, 8, 9, 9, 9, 10, 10, 11, 
            11, 11, 12, 12, 12, 12, 12, 13, 13, 13, 13, 14, 14, 14, 14, 15, 
            15, 15, 16, 16, 16, 16, 16, 17, 17, 17, 17, 17, 17, 18, 18, 18, 
            18, 18, 18, 18, 19, 19, 19, 19, 19, 20, 20, 20
        )
        doRLEChiselEncodeTest(test)
    }

    it should "encode 1:8, 2:8..." in {
        val test = Seq(
            1, 1, 1, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2, 2, 2, 3, 3, 3, 3, 3, 
            3, 3, 3, 4, 4, 4, 4, 4, 4, 4, 4, 5, 5, 5, 5, 5, 5, 5, 5, 6, 6, 
            6, 6, 6, 6, 6, 6, 7, 7, 7, 7, 7, 7, 7, 7, 8, 8, 8, 8, 8, 8, 8, 8
        )
        doRLEChiselEncodeTest(test)
    }

    it should "encode no dupes" in {
        val test = Seq(
            1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 
            20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 35, 36, 
            37, 38, 39, 40, 41, 42, 43, 44, 45, 46, 47, 48, 49, 50, 51, 52, 53, 
            54, 55, 56, 57, 58, 59, 60, 61, 62, 63, 64
        )
        doRLEChiselEncodeTest(test)
    }

    behavior of "DeltaChiselEncode"
    it should "encode 1 to 64" in {
        val test = Seq(
            1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 
            19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 
            35, 36, 37, 38, 39, 40, 41, 42, 43, 44, 45, 46, 47, 48, 49, 50, 
            51, 52, 53, 54, 55, 56, 57, 58, 59, 60, 61, 62, 63, 64
        )
        doDeltaChiselEncodeTest(test)
    }
    it should "encode 64 to 1" in {
        val test = Seq(
            64, 63, 62, 61, 60, 59, 58, 57, 56, 55, 54, 53, 52, 51, 50, 49,
            48, 47, 46, 45, 44, 43, 42, 41, 40, 39, 38, 37, 36, 35, 34, 33,
            32, 31, 30, 29, 28, 27, 26, 25, 24, 23, 22, 21, 20, 19, 18, 17,
            16, 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1
        )
        doDeltaChiselEncodeTest(test)
    }

    it should "encode 64 of the same int(10 and 0)" in {
        val test1 = Seq.fill(64)(10)
        doDeltaChiselEncodeTest(test1)
        val test2 = Seq.fill(64)(0)
        doDeltaChiselEncodeTest(test2)
    }
}