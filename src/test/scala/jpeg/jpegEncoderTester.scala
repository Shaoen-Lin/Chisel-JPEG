package jpeg

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import java.io.{PrintWriter, File}
import scala.io.Source

class JPEGEncodeChiselTest extends AnyFlatSpec with ChiselScalatestTester {

    def readDataFromFile(fileName: String): Seq[Seq[Int]] = {
        val lines = Source.fromFile(fileName).getLines().toSeq
        require(lines.size == 64, s"File $fileName must contain 64 lines")
        val data = lines.map(_.toInt)
        data.grouped(8).toSeq
    }

    def doJPEGEncodeChiselTest(dataYFile: String, p: JPEGParams): Unit = {
        val dataY = readDataFromFile(dataYFile)
        val componentType = if (dataYFile.contains("y_block")) "Y" else if (dataYFile.contains("cb_block")) "Cb" else "Cr"
        val blockNum = dataYFile.split("_block_")(1).split("\\.")(0)

        test(new JPEGEncodeChisel(p)) { dut =>
            dut.clock.setTimeout(0)
            val baseDir = "/home/phlab/Chisel-JPEG/hw_output/Foward"
            
            Seq("Delta", "huffman", "RLE", "Quant", "DCT", "Zigzag").foreach(d => new File(s"$baseDir/$d").mkdirs())

            val bitstreamPath = s"$baseDir/huffman/${componentType}_block_${blockNum}.hex"
            val writer = new PrintWriter(new File(bitstreamPath))

            println(s"\n=== Starting Encode for $componentType Block $blockNum ===")

            dut.io.in.valid.poke(true.B)
            for (i <- 0 until 8; j <- 0 until 8) {
                if (componentType == "Y") dut.io.in.bits.yComponent(i)(j).poke(dataY(i)(j).S)
                else if (componentType == "Cb") dut.io.in.bits.cbComponent(i)(j).poke(dataY(i)(j).S)
                else dut.io.in.bits.crComponent(i)(j).poke(dataY(i)(j).S)
            }
            dut.clock.step(1)
            dut.io.in.valid.poke(false.B)

            var done = false
            var cycleCount = 0
            var capturedDelta: BigInt = 0
            var capturedRLE = Seq.fill(p.maxOutRLE)(0)
            var hasCapturedInput = false
            var maxACCount = 0

            println(s"--- Monitoring Pipeline Output ---")

            var bitstreamStarted = false

            while (!done && cycleCount < 3000) {
                val currentDelta = dut.io.encodedDeltaY(0).peek().litValue
                
                if (currentDelta != 0 && !hasCapturedInput) {
                    capturedDelta = currentDelta
                    capturedRLE = (0 until p.maxOutRLE).map(k => dut.io.encodedRLEY(k).peek().litValue.toInt)
                    hasCapturedInput = true
                }

                val bsValid = dut.io.bitstreamY.valid.peek().litToBoolean
                val bsBits  = dut.io.bitstreamY.bits.peek().litValue

                if (bsValid) {
                    val hexVal = f"$bsBits%04X"
                    writer.println(hexVal) 
                }

                done = dut.io.doneY.peek().litToBoolean
                dut.clock.step(1)
                cycleCount += 1
            }
            writer.close()

            val deltaWriter = new PrintWriter(new File(s"$baseDir/Delta/${componentType}_block_${blockNum}_delta.txt"))
            deltaWriter.println(s"$capturedDelta")
            deltaWriter.close()

            val rleWriter = new PrintWriter(new File(s"$baseDir/RLE/${componentType}_block_${blockNum}_rle.txt"))

            for (i <- 0 until maxACCount by 2) {
                rleWriter.println(s"${capturedRLE(i)} ${capturedRLE(i+1)}")
            }
            rleWriter.println("0 0") 
            rleWriter.close()

            val quantOut = if(componentType=="Y") dut.io.quantOutY else if(componentType=="Cb") dut.io.quantOutCb else dut.io.quantOutCr
            val quantWriter = new PrintWriter(new File(s"$baseDir/Quant/chisel_quant_${componentType}.txt"))
            for (i <- 0 until p.numRows; j <- 0 until p.numCols) {
                quantWriter.println(s"${quantOut(i)(j).peek().litValue}")
            }
            quantWriter.close()

            val zigzagOut = if(componentType=="Y") dut.io.zigzagOutY else if(componentType=="Cb") dut.io.zigzagOutCb else dut.io.zigzagOutCr
            val zigzagWriter = new PrintWriter(new File(s"$baseDir/Zigzag/chisel_zigzag_${componentType}.txt"))
            for (i <- 0 until p.totalElements) {
                zigzagWriter.println(s"${zigzagOut(i).peek().litValue}")
            }
            zigzagWriter.close()

            println(s"Successfully finished $componentType block $blockNum in $cycleCount cycles.")
        }
    }
    
    behavior of "Top-level JPEG Encode Chisel"

    it should "Encode Y Component" in {
        val p = JPEGParams(8, 8, 1, true)
        val yDataFile = "hw_output/y_block_0.txt"
        if (new java.io.File(yDataFile).exists) doJPEGEncodeChiselTest(yDataFile, p)
    }

    it should "Encode Cb Component" in {
        val p = JPEGParams(8, 8, 2, true)
        val cbDataFile = "hw_output/cb_block_0.txt"
        if (new java.io.File(cbDataFile).exists) doJPEGEncodeChiselTest(cbDataFile, p)
    }

    it should "Encode Cr Component" in {
        val p = JPEGParams(8, 8, 2, true)
        val crDataFile = "hw_output/cr_block_0.txt"
        if (new java.io.File(crDataFile).exists) doJPEGEncodeChiselTest(crDataFile, p)
    }
}