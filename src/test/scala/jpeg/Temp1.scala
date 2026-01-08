package jpeg

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import java.io._
import scala.io.Source

class BackEndTester extends AnyFlatSpec with ChiselScalatestTester {
    behavior of "JPEG Back-End Pipeline (RLE to IDCT)"

    // 測試用的臨時 Top Module
    class JPEGBackend(p: JPEGParams) extends Module {
        val io = IO(new Bundle {
            val rleIn = Flipped(Valid(new Bundle {
                val data = Vec(p.maxOutRLE, SInt(16.W))
                val length = UInt(8.W)
            }))
            val dcDiffIn = Input(SInt(16.W))
            val pixelOut = Valid(Vec(8, Vec(8, SInt(9.W))))

            // --- Debug Ports (監視器) ---
            val dbg_rle     = Output(Valid(Vec(p.totalElements, SInt(16.W))))
            val dbg_delta   = Output(Valid(Vec(p.totalElements, SInt(16.W))))
            val dbg_zigzag  = Output(Valid(Vec(p.numRows, Vec(p.numCols, SInt(16.W)))))
            val dbg_quant   = Output(Valid(Vec(p.numRows, Vec(p.numCols, SInt(32.W)))))
        })

        // 1. RLE Decoder
        val rle = Module(new RLEChiselDecode(p))
        rle.io.in.valid := io.rleIn.valid
        rle.io.in.bits := io.rleIn.bits
        
        io.dbg_rle.valid := rle.io.out.valid
        io.dbg_rle.bits := rle.io.out.bits

        // 2. Delta Decoder
        val delta = Module(new DeltaChiselDecode(p))
        delta.io.in.valid := rle.io.out.valid
        delta.io.in.bits.data := rle.io.out.bits
        when(rle.io.out.valid) { 
            delta.io.in.bits.data(0) := io.dcDiffIn 
        }

        io.dbg_delta.valid := delta.io.out.valid
        io.dbg_delta.bits := delta.io.out.bits

        // 3. Zigzag (Parallel Version)
        val invZigZag = Module(new InverseZigZagChisel(p))
        invZigZag.io.in.valid := delta.io.out.valid
        invZigZag.io.in.bits.zigzagIn := delta.io.out.bits

        io.dbg_zigzag.valid := invZigZag.io.matrixOut.valid
        io.dbg_zigzag.bits := invZigZag.io.matrixOut.bits

        // 4. Quantization
        val invQuant = Module(new InverseQuantizationChisel(p))
        invQuant.io.in.valid := invZigZag.io.matrixOut.valid
        invQuant.io.in.bits.data := invZigZag.io.matrixOut.bits
        invQuant.io.quantTable := VecInit(p.getQuantTableLuminance.map(row => VecInit(row.map(_.S(12.W)))))

        io.dbg_quant.valid := invQuant.io.out.valid
        io.dbg_quant.bits := invQuant.io.out.bits

        // 5. IDCT
        val idct = Module(new IDCTChisel)
        idct.io.in.valid := invQuant.io.out.valid
        idct.io.in.bits.matrixIn := VecInit(invQuant.io.out.bits.map(r => VecInit(r.map(_.asSInt))))

        io.pixelOut.valid := idct.io.idctOut.valid
        io.pixelOut.bits := idct.io.idctOut.bits
    }

    it should "monitor each stage of the pipeline" in {
        val p = JPEGParams() 
        test(new JPEGBackend(p)).withAnnotations(Seq(WriteVcdAnnotation)) { dut =>
            
            // --- 讀檔準備資料 ---
            val deltaSrc = Source.fromFile("hw_output/Inverse/Delta/Y_block_0_delta.txt").getLines().mkString
            val dcVal = "-?\\d+".r.findAllIn(deltaSrc.replaceAll("\\[.*?\\]", "")).toSeq.last.toInt

            val rleSrc = Source.fromFile("hw_output/Inverse/RLE/Y_block_0_rle.txt").getLines()
            var rleBuffer = Array.fill(p.maxOutRLE)(0) 
            var idx = 0
            for (line <- rleSrc) {
                val clean = line.replaceAll("\\[.*?\\]", "").trim
                if (clean.nonEmpty) {
                    val nums = "-?\\d+".r.findAllIn(clean).map(_.toInt).toSeq
                    if (nums.length >= 2) {
                        rleBuffer(idx) = nums(0); rleBuffer(idx+1) = nums(1); idx += 2
                    }
                }
            }

            // --- 開始輸入 ---
            dut.io.rleIn.valid.poke(false.B)
            dut.clock.step()

            println(s"\n=== Start Simulation (Injection: DC=$dcVal) ===")
            
            dut.io.rleIn.valid.poke(true.B)
            dut.io.rleIn.bits.length.poke(idx.U)
            dut.io.dcDiffIn.poke(dcVal.S)
            for (i <- 0 until p.maxOutRLE) {
                dut.io.rleIn.bits.data(i).poke(rleBuffer(i).S)
            }
            dut.clock.step()
            dut.io.rleIn.valid.poke(false.B)

            var done = false // [修正] 用變數控制結束，取代 return

            // --- 逐週期監控 ---
            for (cycle <- 1 to 500 if !done) {
                dut.clock.step()

                // [更新] 檢查 Quantization 輸出 (印出完整 8x8)
                if (dut.io.dbg_quant.valid.peek().litToBoolean) {
                    println(s"[Cycle $cycle] Quantization Finished! (Full Dequant Matrix)")
                    println("=== Dequantized 8x8 Matrix (Input to IDCT) ===")
                    for (r <- 0 until 8) {
                        print("[ ")
                        for (c <- 0 until 8) {
                             // 使用 %6d 讓對齊漂亮一點
                             print(f"${dut.io.dbg_quant.bits(r)(c).peek().litValue.toInt}%6d ")
                        }
                        println("]")
                    }
                    println("============================================")
                }

                // 檢查最終 IDCT 輸出
                if (dut.io.pixelOut.valid.peek().litToBoolean) {
                    println(s"\n[Cycle $cycle] *** IDCT Finished! (Final Result) ***")
                    println("=== Final 8x8 Pixel Block ===")
                    for (r <- 0 until 8) {
                        print("[ ")
                        for (c <- 0 until 8) {
                            print(f"${dut.io.pixelOut.bits(r)(c).peek().litValue.toInt}%4d ")
                        }
                        println("]")
                    }
                    println("=========================================")
                    done = true // [修正] 標記結束
                }
            }
            
            if (!done) {
                println("=== Simulation Timeout (End of 500 cycles) ===")
            }
        }
    }
}