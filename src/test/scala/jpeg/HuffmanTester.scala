package jpeg

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

class HuffmanAcEncoderTest extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "HuffmanAcEncoder"

  it should "encode AC values correctly" in {
    test(new HuffmanAcEncoder) { dut =>
      def check(run: Int, size: Int, amplitude: Int, isLuminance: Boolean, expectedCode: Int, expectedLen: Int) = {
        dut.io.run.poke(run.U)
        dut.io.size.poke(size.U)
        dut.io.amplitude.poke(amplitude.S)
        dut.io.isLuminance.poke(isLuminance.B)
        dut.clock.step(1)

        val outBits = dut.io.out.bits.peek().litValue
        val outLen = dut.io.out.length.peek().litValue

        dut.io.out.bits.expect(expectedCode.U)
        dut.io.out.length.expect(expectedLen.U)
      }

      // 1. EOB (Run=0, Size=0, Luma) -> Table: "b1010" (0xA), Len 4
      check(0, 0, 0, true, 0xA, 4)
      // 2. Run=0, Size=1 (Luma) -> Table: "b00" (0x0), Len 2
      check(0, 1, 1, true, 0x0, 2)
      // 3. Run=0, Size=1 (Chroma) -> Table: "b01" (0x1), Len 2 
      check(0, 1, -1, false, 0x1, 2)
      // 4. Run=1, Size=1 (Luma) -> Table: "b1100" (0xC), Len 4
      check(1, 1, 1, true, 0xC, 4)
      // 5. Run=0, Size=3 (Chroma) -> Table: "b1010" (0xA), Len 4
      check(0, 3, -3, false, 0xA, 4)
    }
  }
}

class HuffmanDcEncoderTest extends AnyFlatSpec with ChiselScalatestTester {
 behavior of "HuffmanDcEncoder"
 it should "encode DC values correctly" in {
   test(new HuffmanDcEncoder) { dut =>
     def check(value: Int, isLuminance: Boolean, expectedCode: Int, expectedLen: Int) = {
       dut.io.in.bits.value.poke(value.S)
       dut.io.in.bits.isLuminance.poke(isLuminance.B)
       dut.io.in.valid.poke(true.B)
       dut.clock.step(1)
       dut.io.out.bits.bits.expect(expectedCode.U)
       dut.io.out.bits.length.expect(expectedLen.U)
     }
     check(0, true, 0x0, 2)
     check(1, true, 0x2, 3) // 1 => 1 bit(Category) : 010
     check(3, true, 0x3, 3) // 3 => 2 bit(Category) : 011
   }
 }
}

class HuffmanAcDecoderTest extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "HuffmanAcDecoder"
  it should "decode AC lookups correctly" in {
    test(new HuffmanAcDecoder) { dut =>
      def check(bits: Int, length: Int, isLuminance: Boolean, expRun: Int, expSize: Int, shouldSuccess: Boolean) = {
        dut.io.in.bits.poke(bits.U)
        dut.io.in.length.poke(length.U)
        dut.io.in.isLuminance.poke(isLuminance.B)
        dut.clock.step(1)
        if (shouldSuccess) {
            dut.io.out.success.expect(true.B)
            dut.io.out.run.expect(expRun.U)
            dut.io.out.size.expect(expSize.U)
        } else {
            dut.io.out.success.expect(false.B)
        }
      }

      check(0xA, 4, true, 0, 0, true)
      
      check(0x0, 2, true, 0, 1, true)
  
      check(0x1, 2, false, 0, 1, true) 
    }
  }
}

class HuffmanDcDecoderTest extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "HuffmanDcDecoder"
  it should "decode DC lookups correctly" in {
    test(new HuffmanDcDecoder) { dut =>
      def check(bits: Int, length: Int, isLuminance: Boolean, expCat: Int, shouldSuccess: Boolean) = {
        dut.io.in.bits.poke(bits.U)
        dut.io.in.length.poke(length.U)
        dut.io.in.isLuminance.poke(isLuminance.B)
        dut.clock.step(1)
        if (shouldSuccess) {
            dut.io.out.success.expect(true.B)
            dut.io.out.category.expect(expCat.U)
        } else {
            dut.io.out.success.expect(false.B)
        }
      }
      check(0x0, 2, true, 0, true) 
      check(0x2, 3, true, 1, true)
      check(0x7, 3, true, 0, false) 
    }
  }
}

class HuffmanStreamEncoderChiselTest extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "HuffmanStreamEncoder"

  it should "encode a RLE stream correctly" in {
    val p = JPEGParams(8, 8, 1)
    test(new HuffmanStreamEncoder(p)) { dut =>
      
      val dcVal = -3
      
      val rleData = Array.fill(p.maxOutRLE)(0)
      rleData(0) = 1  // Run
      rleData(1) = -2 // Value
      rleData(2) = 0  // Run (EOB)
      rleData(3) = 0  // Value (EOB)
      
      dut.io.valid.poke(true.B)
      dut.io.isLuminance.poke(true.B)
      dut.io.dcDiff.poke(dcVal.S)
      
      for(i <- 0 until p.maxOutRLE) {
        dut.io.acRLE(i).poke(rleData(i).S)
      }
      
      dut.clock.step(1)
      dut.io.valid.poke(false.B)
      
      println("--- Start Encoding ---")
      
      var outputBits = BigInt(0)
      var cycles = 0
      while(!dut.io.done.peek().litToBoolean && cycles < 100) {
        dut.clock.step(1)
        if(dut.io.out.valid.peek().litToBoolean) {
          val bits = dut.io.out.bits.peek().litValue
          outputBits = bits
        }
        cycles += 1
      }
      
      assert(outputBits > 0, "Should produce output")
      assert(outputBits == 0x66DA, s"Expected 0x66DA, got 0x${outputBits.toString(16)}")
      println(s"Test 1 Passed: Got 0x${outputBits.toString(16)}")
    }
  }
  
  it should "encode simple positive values (DC=1, AC=1)" in {
    val p = JPEGParams(8, 8, 1)
    test(new HuffmanStreamEncoder(p)) { dut =>
      val rleData = Array.fill(p.maxOutRLE)(0)
      rleData(0) = 0; rleData(1) = 1 
      rleData(2) = 0; rleData(3) = 0 

      dut.io.valid.poke(true.B)
      dut.io.isLuminance.poke(true.B)
      dut.io.dcDiff.poke(1.S) 
      for(i <- 0 until p.maxOutRLE) dut.io.acRLE(i).poke(rleData(i).S)
      
      dut.clock.step(1)
      dut.io.valid.poke(false.B)

      var result = BigInt(0)
      while(!dut.io.done.peek().litToBoolean) {
        if(dut.io.out.valid.peek().litToBoolean) result = dut.io.out.bits.peek().litValue
        dut.clock.step(1)
      }

      assert(result == 0x29A)
      println(s"Test 2 Passed: Got 0x${result.toString(16)}")
    }
  }
  
  it should "encode ZRL and multiple ACs (Total > 16 bits)" in {
    val p = JPEGParams(8, 8, 1)
    test(new HuffmanStreamEncoder(p)) { dut =>
      val rleData = Array.fill(p.maxOutRLE)(0)
      rleData(0) = 15; rleData(1) = 0 // ZRL (15/0)
      rleData(2) = 0;  rleData(3) = 5 // AC: (Run=0, Val=5)
      rleData(4) = 0;  rleData(5) = 0 // EOB

      dut.io.valid.poke(true.B)
      dut.io.isLuminance.poke(true.B)
      dut.io.dcDiff.poke(0.S) // DC=0
      for(i <- 0 until p.maxOutRLE) dut.io.acRLE(i).poke(rleData(i).S)
      
      dut.clock.step(1)
      dut.io.valid.poke(false.B)

      val outputs = scala.collection.mutable.ArrayBuffer[BigInt]()
      while(!dut.io.done.peek().litToBoolean) {
        if(dut.io.out.valid.peek().litToBoolean) {
          outputs += dut.io.out.bits.peek().litValue
        }
        dut.clock.step(1)
      }

      assert(outputs.length == 2)
      assert(outputs(0) == 0x3FCC) 
      assert(outputs(1) == 0x5A) 
      println(s"Test 3 Passed: Got 0x${outputs(0).toString(16)} and 0x${outputs(1).toString(16)}")
    }
  }
  
}

class HuffmanStreamDecoderChiselTest extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "HuffmanStreamDecoder"

  it should "decode a simple stream (DC + EOB)" in {
    test(new HuffmanStreamDecoder(JPEGParams(8, 8, 0))) { dut =>
      
      // Bitstream: 0, 0 (DC=0), 1, 0, 1, 0 (AC=EOB)
      val stream = Seq(0, 0, 1, 0, 1, 0) 

      dut.io.in.valid.poke(true.B)
      dut.io.isLuminance.poke(true.B) 

      var dcDecodedCount = 0 
      var acDecodedCount = 0
      var eobDetected = false

      println("Start Simulation...")

      for (bit <- stream) {
        dut.io.in.bits.poke(bit.B)
        dut.clock.step(1)

        if (dut.io.outDC.valid.peek().litToBoolean) {
            println(s"DC Valid Detected! Value: ${dut.io.outDC.bits.peek().litValue}")
            dut.io.outDC.bits.expect(0.S)
            dcDecodedCount += 1
        }

        if (dut.io.outAC.valid.peek().litToBoolean) {
            val run = dut.io.outAC.bits.run.peek().litValue
            val value = dut.io.outAC.bits.value.peek().litValue
            println(s"AC Valid Detected! Run: $run, Value: $value")
            acDecodedCount += 1
        }
        
        if (dut.io.endOfBlock.peek().litToBoolean) {
            println("End of Block Detected!")
            eobDetected = true
        }
      }

      assert(dcDecodedCount == 1, "Error: DC should be detected exactly once")
      assert(eobDetected == true, "Error: EOB should be detected")
      
      println("Test Passed!")
    }
  }
  
  it should "decode positive values (DC=1, AC=1)" in {
    test(new HuffmanStreamDecoder(JPEGParams(8, 8, 0))) { dut =>
      val stream = Seq(0, 1, 0, 1,  0, 0, 1,  1, 0, 1, 0)
      
      dut.io.in.valid.poke(true.B)
      dut.io.isLuminance.poke(true.B)

      var checked = 0
      println("--- Test 2 Start ---")
      for (bit <- stream) {
        dut.io.in.bits.poke(bit.B)
        dut.clock.step(1)

        if (dut.io.outDC.valid.peek().litToBoolean) {
          dut.io.outDC.bits.expect(1.S)
          println("DC Correct: 1")
          checked += 1
        }
        if (dut.io.outAC.valid.peek().litToBoolean) {
          dut.io.outAC.bits.run.expect(0.U)
          dut.io.outAC.bits.value.expect(1.S)
          println("AC Correct: Run=0, Val=1")
          checked += 1
        }
        if (dut.io.endOfBlock.peek().litToBoolean) {
          println("EOB Detected")
          checked += 1
        }
      }
      assert(checked == 3, "Should detect DC, 1 AC, and EOB")
    }
  }

  it should "decode negative values (DC=-3, AC=-2)" in {
    test(new HuffmanStreamDecoder(JPEGParams(8, 8, 0))) { dut =>
      val stream = Seq(0, 1, 1, 0, 0,  0, 1, 0, 1,  1, 0, 1, 0)

      dut.io.in.valid.poke(true.B)
      dut.io.isLuminance.poke(true.B)

      var checked = 0
      println("--- Test 3 Start ---")
      for (bit <- stream) {
        dut.io.in.bits.poke(bit.B)
        dut.clock.step(1)

        if (dut.io.outDC.valid.peek().litToBoolean) {
          dut.io.outDC.bits.expect(-3.S)
          println("DC Correct: -3")
          checked += 1
        }
        if (dut.io.outAC.valid.peek().litToBoolean) {
          dut.io.outAC.bits.run.expect(0.U)
          dut.io.outAC.bits.value.expect(-2.S)
          println("AC Correct: Run=0, Val=-2")
          checked += 1
        }
      }
      assert(checked >= 2) 
    }
  }

  it should "decode multiple ACs (Run>0)" in {
    test(new HuffmanStreamDecoder(JPEGParams(8, 8, 0))) { dut =>
      val stream = Seq(0, 0, 1, 1, 0, 0, 1, 1, 0, 0, 1, 0, 1, 1, 0, 1, 0)

      dut.io.in.valid.poke(true.B)
      dut.io.isLuminance.poke(true.B)

      var acCount = 0
      println("--- Test 4 Start ---")
      for (bit <- stream) {
        dut.io.in.bits.poke(bit.B)
        dut.clock.step(1)

        if (dut.io.outDC.valid.peek().litToBoolean) {
           dut.io.outDC.bits.expect(0.S)
           println("DC Correct")
        }
        if (dut.io.outAC.valid.peek().litToBoolean) {
           val r = dut.io.outAC.bits.run.peek().litValue
           val v = dut.io.outAC.bits.value.peek().litValue
           println(s"AC Detected: Run=$r, Val=$v")
           
           if (acCount == 0) { // Check AC1
             assert(r == 1 && v == 1)
           } else if (acCount == 1) { // Check AC2
             assert(r == 0 && v == 5)
           }
           acCount += 1
        }
      }
      assert(acCount == 2, "Should decode exactly 2 ACs")
    }
  }

  it should "decode Chrominance stream" in {
    test(new HuffmanStreamDecoder(JPEGParams(8, 8, 0))) { dut =>
      val stream = Seq(0, 1, 1, 0, 1, 0, 0, 0) // 011 + 010 + 00

      dut.io.in.valid.poke(true.B)
      dut.io.isLuminance.poke(false.B) 

      var checked = 0
      println("--- Test 5 Start (Chrominance) ---")
      for (bit <- stream) {
        dut.io.in.bits.poke(bit.B)
        dut.clock.step(1)

        if (dut.io.outDC.valid.peek().litToBoolean) {
          dut.io.outDC.bits.expect(1.S)
          println("Chroma DC Correct: 1")
          checked += 1
        }
        if (dut.io.outAC.valid.peek().litToBoolean) {
          dut.io.outAC.bits.run.expect(0.U)
          dut.io.outAC.bits.value.expect(-1.S)
          println("Chroma AC Correct: -1")
          checked += 1
        }
        if (dut.io.endOfBlock.peek().litToBoolean) {
          println("Chroma EOB Detected")
          checked += 1
        }
      }
      assert(checked == 3)
    }
  }
 }
