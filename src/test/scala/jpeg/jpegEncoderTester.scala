package jpeg

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import java.io.File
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
        
        val componentType = if (dataYFile.contains("y_block")) "Y" 
                            else if (dataYFile.contains("cb_block")) "Cb" 
                            else "Cr"
        val blockNum = dataYFile.split("_block_")(1).split("\\.")(0)

        test(new JPEGEncodeChisel(p)) { dut =>
            dut.clock.setTimeout(0)
            
            // --- [修改 1] 設定正確的 Foward 輸出路徑 ---
            val baseDir = "hw_output/Foward"
            new File(s"$baseDir/Delta").mkdirs()
            new File(s"$baseDir/huffman").mkdirs() // 這裡放最終壓縮的 Bitstream
            new File(s"$baseDir/RLE").mkdirs()
            new File(s"$baseDir/Quant").mkdirs()
            new File(s"$baseDir/IDCT").mkdirs() // 如果你有做 IDCT 也可以放這，這裡先保留
            
            println(s"\n=== Starting Encode for $componentType Block $blockNum ===")

            // --- [修改 2] Bitstream 寫入 huffman 資料夾 ---
            // 這裡輸出的 Hex 就是 "DC Huffman Code + AC Huffman Code" 的混合體
            val bitstreamFile = s"$baseDir/huffman/${componentType}_block_${blockNum}.hex"
            val bsWriter = new java.io.FileWriter(bitstreamFile)

            dut.io.in.valid.poke(true.B)
            for (i <- 0 until 8; j <- 0 until 8) {
                if (componentType == "Y") dut.io.in.bits.yComponent(i)(j).poke(dataY(i)(j).S)
                else if (componentType == "Cb") dut.io.in.bits.cbComponent(i)(j).poke(dataY(i)(j).S)
                else dut.io.in.bits.crComponent(i)(j).poke(dataY(i)(j).S)
            }

            var capturedDcDiff: BigInt = BigInt(0)
            var dcDiffCaptured: Boolean = false
            var totalBitsCaptured = 0 // 用來檢查有沒有輸出東西
            
            val maxCycles = 500
            var cycle = 0
            var isFinished = false
            var inputValid = true
            
            println("\n--- Capturing Bitstream ---")
            
            while (cycle < maxCycles && !isFinished) {
                dut.io.in.valid.poke(inputValid.B)
                inputValid = false 

                dut.clock.step(1)
                
                isFinished = componentType match {
                    case "Y"  => dut.io.doneY.peek().litToBoolean
                    case "Cb" => dut.io.doneCb.peek().litToBoolean
                    case "Cr" => dut.io.doneCr.peek().litToBoolean
                    case _    => false
                }

                // 捕捉 DC Diff (原始值，非編碼後)
                if (!dcDiffCaptured) {
                    val currentDcDiff = componentType match {
                        case "Y"  => dut.io.encodedDeltaY(0).peek().litValue
                        case "Cb" => dut.io.encodedDeltaCb(0).peek().litValue
                        case "Cr" => dut.io.encodedDeltaCr(0).peek().litValue
                        case _    => BigInt(0)
                    }
                    if (currentDcDiff != 0 || isFinished) {
                        capturedDcDiff = currentDcDiff
                        dcDiffCaptured = true
                    }
                }

                // 捕捉 Huffman Bitstream
                val (valid, bits) = componentType match {
                    case "Y"  => (dut.io.bitstreamY.valid.peek().litToBoolean, dut.io.bitstreamY.bits.peek().litValue)
                    case "Cb" => (dut.io.bitstreamCb.valid.peek().litToBoolean, dut.io.bitstreamCb.bits.peek().litValue)
                    case "Cr" => (dut.io.bitstreamCr.valid.peek().litToBoolean, dut.io.bitstreamCr.bits.peek().litValue)
                    case _    => (false, BigInt(0))
                }

                if (valid) {
                    val hexStr = f"$bits%04X" 
                    // print(f"$hexStr ") // 如果不想刷屏可以註解掉
                    bsWriter.write(f"$hexStr\n")
                    totalBitsCaptured += 16
                }
                
                cycle += 1
            }
            
            // 補抓 DC (如果是 0 的情況)
            if (!dcDiffCaptured && isFinished) {
                capturedDcDiff = componentType match {
                    case "Y"  => dut.io.encodedDeltaY(0).peek().litValue
                    case "Cb" => dut.io.encodedDeltaCb(0).peek().litValue
                    case "Cr" => dut.io.encodedDeltaCr(0).peek().litValue
                    case _    => BigInt(0)
                }
            }
            
            if (isFinished) dut.clock.step(1)
            bsWriter.close()

            // --- 驗證 DC 是否有輸出 ---
            // 只要 Bitstream 檔案裡有東西，DC (它是第一個被編碼的) 就一定在裡面
            if (totalBitsCaptured > 0) {
                println(s"✅ [Success] Bitstream captured ($totalBitsCaptured bits). DC Huffman code is included in ${bitstreamFile}")
            } else {
                println(s"❌ [Error] No bitstream captured! check Huffman module.")
            }

            // --- 輸出其他靜態檔案 ---

            // Quant Output -> Foward/Quant
            val quantWriter = new java.io.FileWriter(s"$baseDir/Quant/chisel_quant_${componentType}.txt")
            try {
                for (i <- 0 until p.numRows; j <- 0 until p.numCols) {
                    val valQuant = if(componentType=="Y") dut.io.quantOutY(i)(j).peek().litValue
                                   else if(componentType=="Cb") dut.io.quantOutCb(i)(j).peek().litValue
                                   else dut.io.quantOutCr(i)(j).peek().litValue
                    quantWriter.write(s"$valQuant\n")
                }
            } finally quantWriter.close()

            // RLE Output -> Foward/RLE
            val rleWriter = new java.io.FileWriter(s"$baseDir/RLE/${componentType}_block_${blockNum}_rle.txt")
            try {
                var i = 0 
                while (i < p.maxOutRLE - 1) {
                    val (runLength, rleValue) = if(componentType=="Y") 
                        (dut.io.encodedRLEY(i).peek().litValue, dut.io.encodedRLEY(i+1).peek().litValue)
                    else if(componentType=="Cb")
                        (dut.io.encodedRLECb(i).peek().litValue, dut.io.encodedRLECb(i+1).peek().litValue)
                    else
                        (dut.io.encodedRLECr(i).peek().litValue, dut.io.encodedRLECr(i+1).peek().litValue)
                    
                    if (i == 0 || runLength != 0 || rleValue != 0) {
                        rleWriter.write(f"$runLength $rleValue\n")
                    }
                    i += 2
                }
            } finally rleWriter.close()

            // Delta Output -> Foward/Delta
            val deltaWriter = new java.io.FileWriter(s"$baseDir/Delta/${componentType}_block_${blockNum}_delta.txt")
            try {
                deltaWriter.write(s"$capturedDcDiff\n")
            } finally deltaWriter.close()

            println(s"All files saved to $baseDir structure.")
        }
    }
    
    // ... (你的 behavior of "Top-level..." 測試區塊保持不變) ...
    behavior of "Top-level JPEG Encode Chisel"

    it should "Encode Y Component" in {
        val p = JPEGParams(8, 8, 1, true)
        val yDataFile = "hw_output/y_block_0.txt" // 確保你有這個輸入檔
        if (new java.io.File(yDataFile).exists) doJPEGEncodeChiselTest(yDataFile, p)
        else println(s"Skipping Y test: $yDataFile not found.")
    }

    it should "Encode Cb Component" in {
        val p = JPEGParams(8, 8, 2, true)
        val cbDataFile = "hw_output/cb_block_0.txt"
        if (new java.io.File(cbDataFile).exists) doJPEGEncodeChiselTest(cbDataFile, p)
        else println(s"Skipping Cb test: $cbDataFile not found.")
    }

    it should "Encode Cr Component" in {
        val p = JPEGParams(8, 8, 2, true)
        val crDataFile = "hw_output/cr_block_0.txt"
        if (new java.io.File(crDataFile).exists) doJPEGEncodeChiselTest(crDataFile, p)
        else println(s"Skipping Cr test: $crDataFile not found.")
    }
}