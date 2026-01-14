package jpeg

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import java.io._
import java.nio.file.{Files, Paths}

class JPEGDecodeChiselTest extends AnyFlatSpec with ChiselScalatestTester {

    it should "stream REAL JPEG bytes and Dump Files for ALL Components" in {
        val p = JPEGParams() 
        val baseDir = "hw_output/TopFullDecode"
        val components = Seq("Y", "Cb", "Cr") 

        def createWriter(path: String): BufferedWriter = {
            val file = new File(path)
            Option(file.getParentFile).foreach(_.mkdirs())
            new BufferedWriter(new FileWriter(file))
        }
        
        val writers = components.indices.map { i =>
            val compName = components(i)
            i -> Map(
                "huffman"-> createWriter(s"$baseDir/$compName/dump_huffman_stream.txt"),
                "rle"    -> createWriter(s"$baseDir/$compName/dump_rle.txt"),
                "delta"  -> createWriter(s"$baseDir/$compName/dump_delta.txt"),
                "zigzag" -> createWriter(s"$baseDir/$compName/dump_zigzag.txt"),
                "quant"  -> createWriter(s"$baseDir/$compName/dump_quant.txt"),
                "idct"   -> createWriter(s"$baseDir/$compName/dump_idct.txt")
            )
        }.toMap

        def write2D(writer: BufferedWriter, cycle: Int, name: String, data: Seq[Seq[BigInt]]): Unit = {
            writer.write(s"--- Cycle $cycle ($name) ---\n")
            data.foreach { row => writer.write(row.map(v => f"$v%6d").mkString(" ") + "\n") }
            writer.write("\n")
            writer.flush() 
        }
        
        def write1DAsGrid(writer: BufferedWriter, cycle: Int, name: String, data: Seq[BigInt]): Unit = {
            writer.write(s"--- Cycle $cycle ($name) ---\n")
            val rows = data.grouped(8)
            rows.foreach { row => writer.write(row.map(v => f"$v%6d").mkString(" ") + "\n") }
            writer.write("\n")
            writer.flush() 
        }

        test(new JPEGDecodeChisel(p)) { dut =>
            dut.clock.setTimeout(500000) 

            println("\n=== [System Test] Starting Full Decode ===")
            
            val inputStreamFile = "hw_output/final_encoded.jpg" 
            var byteStream: Seq[Int] = Seq()

            try {
                if (Files.exists(Paths.get(inputStreamFile))) {
                    val byteArray = Files.readAllBytes(Paths.get(inputStreamFile))
                    byteStream = byteArray.map(_.toInt & 0xFF).toSeq
                    println(s"[Info] Loaded ${byteStream.length} bytes from $inputStreamFile.")
                } else {
                    println(s"[Error] File not found: $inputStreamFile. Using Dummy Data.")
                    byteStream = Seq(0xFF, 0xD8, 0xFF, 0xE0) 
                }
            } catch {
                case e: Exception => println(s"[Error] Exception reading file: ${e.getMessage}")
            }

            var ptr = 0
            var cycles = 0
            val totalBytes = byteStream.length
            
            val expectedBlocks = 3 
            
            var cntRLE = 0; var cntDelta = 0; var cntZigzag = 0; var cntQuant = 0; var cntIDCT = 0 
            
            var prevRleValid = false; var prevDeltaValid = false
            var prevZigzagValid = false; var prevQuantValid = false; var prevPixelValid = false

            val maxCycles = 300000 

            while (cntIDCT < expectedBlocks && cycles < maxCycles) { 
                dut.clock.step()
                cycles += 1

                if (ptr < totalBytes) {
                    dut.io.streamIn.valid.poke(true.B)
                    dut.io.streamIn.bits.poke(byteStream(ptr).U)
                    ptr += 1
                } else {
                    dut.io.streamIn.valid.poke(false.B)
                }

                val currComp = dut.io.dbg_component.peek().litValue.toInt
                val huffWriter = writers(currComp)("huffman")

                if (dut.io.dbg_huffman_dc.valid.peek().litToBoolean) {
                    val dcVal = dut.io.dbg_huffman_dc.bits.peek().litValue
                    huffWriter.write(s"$dcVal\n")
                    huffWriter.flush()
                }

                if (dut.io.dbg_huffman_ac.valid.peek().litToBoolean) {
                    val run = dut.io.dbg_huffman_ac.bits.run.peek().litValue
                    val value = dut.io.dbg_huffman_ac.bits.value.peek().litValue
                    huffWriter.write(s"$run $value\n")
                    huffWriter.flush()
                }

                val currRleValid = dut.io.dbg_rle_out.valid.peek().litToBoolean
                if (currRleValid && !prevRleValid) {
                    val compIdx = cntRLE % 3
                    write1DAsGrid(writers(compIdx)("rle"), cycles, "RLE Output", dut.io.dbg_rle_out.bits.peek().map(_.litValue))
                    cntRLE += 1
                }
                prevRleValid = currRleValid

                // --- 4. Delta (DPCM) ---
                val currDeltaValid = dut.io.dbg_delta_out.valid.peek().litToBoolean
                if (currDeltaValid && !prevDeltaValid) {
                    val compIdx = cntDelta % 3
                    write1DAsGrid(writers(compIdx)("delta"), cycles, "Delta/DPCM Output", dut.io.dbg_delta_out.bits.peek().map(_.litValue))
                    cntDelta += 1
                }
                prevDeltaValid = currDeltaValid

                // --- 5. ZigZag ---
                val currZigzagValid = dut.io.dbg_zigzag_out.valid.peek().litToBoolean
                if (currZigzagValid && !prevZigzagValid) {
                    val compIdx = cntZigzag % 3 
                    write2D(writers(compIdx)("zigzag"), cycles, "Zigzag Output", dut.io.dbg_zigzag_out.bits.peek().map(_.map(_.litValue)))
                    cntZigzag += 1
                }
                prevZigzagValid = currZigzagValid

                // --- 6. Quantization ---
                val currQuantValid = dut.io.dbg_quant_out.valid.peek().litToBoolean
                if (currQuantValid && !prevQuantValid) {
                    val compIdx = cntQuant % 3
                    write2D(writers(compIdx)("quant"), cycles, "Inverse Quant Output", dut.io.dbg_quant_out.bits.peek().map(_.map(_.litValue)))
                    cntQuant += 1
                }
                prevQuantValid = currQuantValid

                // --- 7. IDCT (Pixel) ---
                val currPixelValid = dut.io.pixelOut.valid.peek().litToBoolean
                if (currPixelValid && !prevPixelValid) {
                    val compIdx = cntIDCT % 3
                    val w = writers(compIdx)
                    write2D(w("idct"), cycles, "Final Pixel Output", dut.io.pixelOut.bits.peek().map(_.map(_.litValue)))
                    
                    println(s"[Testbench] SUCCESS: Block #$cntIDCT (Comp ${components(compIdx)}) decoded at cycle $cycles")
                    cntIDCT += 1
                }
                prevPixelValid = currPixelValid
            }
            
            println(s"\n=== Simulation Stopped at Cycle $cycles ===")
            println(s"Decoded Blocks: $cntIDCT / $expectedBlocks")
            
            if (cntIDCT < expectedBlocks) {
                 println("[Warning] Simulation finished but not all blocks were decoded. Check if maxCycles is too small or pipeline stalled.")
            }

            writers.values.foreach(map => map.values.foreach(_.close()))
        }
    }
}