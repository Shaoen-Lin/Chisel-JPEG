package jpeg

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import java.io._
import java.nio.file.{Files, Paths}

class JPEGDecodeChiselTest extends AnyFlatSpec with ChiselScalatestTester {
    behavior of "JPEG Decoder Debugger"

    // ---------------------------------------------------------
    // 寫檔工具 (不變)
    // ---------------------------------------------------------
    def createWriter(path: String): BufferedWriter = {
        val file = new File(path)
        Option(file.getParentFile).foreach(_.mkdirs())
        new BufferedWriter(new FileWriter(file), 65536) 
    }

    def write2D(writer: BufferedWriter, cycle: Int, name: String, data: Seq[Seq[BigInt]]): Unit = {
        writer.write(s"--- Cycle $cycle ($name) ---\n")
        data.foreach { row => writer.write(row.map(v => f"$v%6d").mkString(" ")) ; writer.write("\n") }
        writer.write("\n")
    }

    // ---------------------------------------------------------
    // 主測試邏輯
    // ---------------------------------------------------------
    it should "Debug: Check why Hardware is STUCK" in {
        val p = JPEGParams()
        val baseDir = "hw_output/Debug"
        
        // 只開一個 Writer 檢查 IDCT 輸出就好
        val writer = createWriter(s"$baseDir/pixel_out_debug.txt")

        try {
            // [嚴重警告] 這裡絕對不要加 WriteVcdAnnotation，除非你想再等 1.5 小時
            test(new JPEGDecodeChisel(p)) { dut =>
                
                dut.clock.setTimeout(50000)

                // 1. 讀檔
                val inputStreamFile = "hw_output/final_encoded.jpg" 
                var byteStream: Seq[Int] = Seq()
                try {
                    val byteArray = Files.readAllBytes(Paths.get(inputStreamFile))
                    byteStream = byteArray.map(_.toInt & 0xFF).toSeq
                    println(s"[Info] Loaded ${byteStream.length} bytes.")
                    if (byteStream.length < 100) println("[Warning] File size is suspiciously small!")
                } catch {
                    case e: Exception => 
                        println(s"[Error] Cannot read file: ${e.getMessage}")
                        byteStream = Seq(0xFF, 0xD8, 0xFF, 0xE0) 
                }

                println("=== FAST Simulation Started ===")
                var ptr = 0
                var cycles = 0
                val totalBytes = byteStream.length
                var finishCounter = 0 
                var hasOutput = false

                // 2. 模擬迴圈
                while (finishCounter < 2000) { // 等待結束的時間縮短，因為如果是死路，等再久也沒用
                    dut.clock.step()
                    cycles += 1

                    // --- Input Logic ---
                    if (ptr < totalBytes) {
                        dut.io.streamIn.valid.poke(true.B)
                        dut.io.streamIn.bits.poke(byteStream(ptr).U)
                        // 假設沒有 Ready 訊號，若有請自行加入
                        // if (dut.io.streamIn.ready.peek().litToBoolean) ptr += 1
                        ptr += 1 
                    } else {
                        dut.io.streamIn.valid.poke(false.B)
                        dut.io.streamIn.bits.poke(0.U)
                        finishCounter += 1
                    }

                    // --- Debug Monitor (關鍵!) ---
                    
                    // 1. 檢查有沒有任何 Valid 訊號曾經變高過？
                    val rleValid = dut.io.dbg_rle_out.valid.peek().litToBoolean
                    val idctValid = dut.io.pixelOut.valid.peek().litToBoolean

                    if (rleValid) println(s"[DEBUG] Cycle $cycles: RLE Output Valid!")
                    if (idctValid) {
                        println(s"[Success] Cycle $cycles: IDCT Output Valid! (Data is coming out)")
                        hasOutput = true
                        write2D(writer, cycles, "Pixel", dut.io.pixelOut.bits.peek().map(_.map(_.litValue)))
                    }

                    // 2. 每 1000 cycle 回報一次，讓我們知道它沒死
                    if (cycles % 1000 == 0) {
                        val currentComp = dut.io.dbg_component.peek().litValue
                        println(s"[Status] Cycle: $cycles | InputPtr: $ptr/$totalBytes | Component: $currentComp")
                        // 如果你有把 Parser 的 state 接出來，可以在這裡 peek
                        // println(s"Parser State: ${dut.io.dbg_state.peek().litValue}") 
                    }
                }

                println(s"=== Simulation Finished at Cycle $cycles ===")
                if (!hasOutput) {
                    println("!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!")
                    println("[ERROR] No output generated. The hardware is likely stuck.")
                    println("Possible causes:")
                    println("1. Header Parsing failed (Input file issue?).")
                    println("2. Input Driver is too fast (Missing `ready` check?).")
                    println("3. Logic bug in Marker Parser.")
                    println("!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!")
                }
            }
        } finally {
            writer.flush()
            writer.close()
            println("File closed.")
        }
    }
}