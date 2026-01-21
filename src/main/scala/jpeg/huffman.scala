package jpeg

import chisel3._
import chisel3.util._

// ==================================================================
// Shared Huffman Tables (Pure Data)
// ==================================================================
object HuffmanTables {
  // (RunSize, Code, Length)
  val lumAcEntries = Seq(
    (0x00, 0x0A, 4), (0x01, 0x00, 2), (0x02, 0x01, 2), (0x03, 0x04, 3),
    (0x04, 0x0B, 4), (0x05, 0x1A, 5), (0x06, 0x78, 7), (0x07, 0xF8, 8),
    (0x08, 0x3F6, 10), (0x09, 0xFF82, 16), (0x0A, 0xFF83, 16), 
    (0x11, 0x0C, 4), (0x12, 0x1B, 5), (0x13, 0x79, 7), (0x14, 0x1F6, 9), (0x15, 0x7F6, 11),
    (0x16, 0xFF84, 16), (0x17, 0xFF85, 16), (0x18, 0xFF86, 16), (0x19, 0xFF87, 16), (0x1A, 0xFF88, 16),
    (0x21, 0x1C, 5), (0x22, 0xF9, 8), (0x23, 0x3F7, 10), (0x24, 0xFF4, 12), (0x25, 0xFF89, 16),
    (0x26, 0xFF8A, 16), (0x27, 0xFF8B, 16), (0x28, 0xFF8C, 16), (0x29, 0xFF8D, 16), (0x2A, 0xFF8E, 16),
    (0x31, 0x3A, 6), (0x32, 0x1F7, 9), (0x33, 0xFF5, 12), (0x34, 0xFF8F, 16), (0x35, 0xFF90, 16),
    (0x36, 0xFF91, 16), (0x37, 0xFF92, 16), (0x38, 0xFF93, 16), (0x39, 0xFF94, 16), (0x3A, 0xFF95, 16),
    (0x41, 0x3B, 6), (0x42, 0x3F8, 10), (0x43, 0xFF96, 16), (0x44, 0xFF97, 16), (0x45, 0xFF98, 16),
    (0x46, 0xFF99, 16), (0x47, 0xFF9A, 16), (0x48, 0xFF9B, 16), (0x49, 0xFF9C, 16), (0x4A, 0xFF9D, 16),
    (0x51, 0x7A, 7), (0x52, 0x7F7, 11), (0x53, 0xFF9E, 16), (0x54, 0xFF9F, 16), (0x55, 0xFFA0, 16),
    (0x56, 0xFFA1, 16), (0x57, 0xFFA2, 16), (0x58, 0xFFA3, 16), (0x59, 0xFFA4, 16), (0x5A, 0xFFA5, 16),
    (0x61, 0x7B, 7), (0x62, 0xFF6, 12), (0x63, 0xFFA6, 16), (0x64, 0xFFA7, 16), (0x65, 0xFFA8, 16),
    (0x66, 0xFFAA, 16), (0x67, 0xFFAB, 16), (0x68, 0xFFAC, 16), (0x69, 0xFFAD, 16), (0x6A, 0xFFAD, 16),
    (0x71, 0xFA, 8), (0x72, 0xFF7, 12), (0x73, 0xFFAE, 16), (0x74, 0xFFAF, 16), (0x75, 0xFFB0, 16),
    (0x76, 0xFFB1, 16), (0x77, 0xFFB2, 16), (0x78, 0xFFB3, 16), (0x79, 0xFFB4, 16), (0x7A, 0xFFB5, 16),
    (0x81, 0x1F8, 9), (0x82, 0x7FC0, 15), (0x83, 0xFFB6, 16), (0x84, 0xFFB7, 16), (0x85, 0xFFB8, 16),
    (0x86, 0xFFB9, 16), (0x87, 0xFFBA, 16), (0x88, 0xFFBB, 16), (0x89, 0xFFBC, 16), (0x8A, 0xFFBD, 16),
    (0x91, 0x1F9, 9), (0x92, 0xFFBE, 16), (0x93, 0xFFBF, 16), (0x94, 0xFFC0, 16), (0x95, 0xFFC1, 16),
    (0x96, 0xFFC2, 16), (0x97, 0xFFC3, 16), (0x98, 0xFFC4, 16), (0x99, 0xFFC5, 16), (0x9A, 0xFFC6, 16),
    (0xA1, 0x1FA, 9), (0xA2, 0xFFC7, 16), (0xA3, 0xFFC8, 16), (0xA4, 0xFFC9, 16), (0xA5, 0xFFCA, 16),
    (0xA6, 0xFFCB, 16), (0xA7, 0xFFCC, 16), (0xA8, 0xFFCD, 16), (0xA9, 0xFFCE, 16), (0xAA, 0xFFCF, 16),
    (0xB1, 0x3F9, 10), (0xB2, 0xFFD0, 16), (0xB3, 0xFFD1, 16), (0xB4, 0xFFD2, 16), (0xB5, 0xFFD3, 16),
    (0xB6, 0xFFD4, 16), (0xB7, 0xFFD5, 16), (0xB8, 0xFFD6, 16), (0xB9, 0xFFD9, 16), (0xBA, 0xFFD8, 16),
    (0xC1, 0x3FA, 10), (0xC2, 0xFFD9, 16), (0xC3, 0xFFDA, 16), (0xC4, 0xFFDB, 16), (0xC5, 0xFFDC, 16),
    (0xC6, 0xFFDD, 16), (0xC7, 0xFFDE, 16), (0xC8, 0xFFDF, 16), (0xC9, 0xFFE0, 16), (0xCA, 0xFFE1, 16),
    (0xD1, 0x7F8, 11), (0xD2, 0xFFE2, 16), (0xD3, 0xFFE3, 16), (0xD4, 0xFFE4, 16), (0xD5, 0xFFE5, 16),
    (0xD6, 0xFFE6, 16), (0xD7, 0xFFE7, 16), (0xD8, 0xFFE8, 16), (0xD9, 0xFFE9, 16), (0xDA, 0xFFEA, 16),
    (0xE1, 0x3FE0, 14), (0xE2, 0xFFEB, 16), (0xE3, 0xFFEC, 16), (0xE4, 0xFFED, 16), (0xE5, 0xFFEE, 16),
    (0xE6, 0xFFEF, 16), (0xE7, 0xFFF0, 16), (0xE8, 0xFFF1, 16), (0xE9, 0xFFF2, 16), (0xEA, 0xFFF3, 16),
    (0xF1, 0x7FC1, 15), (0xF2, 0xFFF4, 16), (0xF3, 0xFFF5, 16), (0xF4, 0xFFF6, 16), (0xF5, 0xFFF7, 16),
    (0xF6, 0xFFF8, 16), (0xF7, 0xFFF9, 16), (0xF8, 0xFFFA, 16), (0xF9, 0xFFFB, 16), (0xFA, 0xFFFC, 16),
    (0xF0, 0x7F9, 11)
  )

  val chrAcEntries = Seq(
    (0x00, 0x00, 2), (0x01, 0x01, 2), (0x02, 0x04, 3), (0x03, 0x0A, 4),
    (0x04, 0x18, 5), (0x05, 0x19, 5), (0x06, 0x38, 6), (0x07, 0x78, 7),
    (0x08, 0x1F4, 9), (0x09, 0x3F6, 10), (0x0A, 0xFF4, 12), 
    (0x11, 0x0B, 4), (0x12, 0x39, 6), (0x13, 0xF6, 8), (0x14, 0x1F5, 9), (0x15, 0x7F6, 11),
    (0x16, 0xFF5, 12), (0x17, 0xFF88, 16), (0x18, 0xFF89, 16), (0x19, 0xFF8A, 16), (0x1A, 0xFF8B, 16),
    (0x21, 0x1A, 5), (0x22, 0xF7, 8), (0x23, 0x3F7, 10), (0x24, 0xFF6, 12), (0x25, 0x7FC2, 15),
    (0x26, 0xFF8C, 16), (0x27, 0xFF8D, 16), (0x28, 0xFF8E, 16), (0x29, 0xFF8F, 16), (0x2A, 0xFF90, 16),
    (0x31, 0x1B, 5), (0x32, 0xF8, 8), (0x33, 0x3F8, 10), (0x34, 0xFF7, 12), (0x35, 0xFF91, 16),
    (0x36, 0xFF92, 16), (0x37, 0xFF93, 16), (0x38, 0xFF94, 16), (0x39, 0xFF95, 16), (0x3A, 0xFF96, 16),
    (0x41, 0x3A, 6), (0x42, 0x1F6, 9), (0x43, 0xFF97, 16), (0x44, 0xFF98, 16), (0x45, 0xFF99, 16),
    (0x46, 0xFF9A, 16), (0x47, 0xFF9B, 16), (0x48, 0xFF9C, 16), (0x49, 0xFF9D, 16), (0x4A, 0xFF9E, 16),
    (0x51, 0x3B, 6), (0x52, 0x3F9, 10), (0x53, 0xFF9F, 16), (0x54, 0xFFA0, 16), (0x55, 0xFFA1, 16),
    (0x56, 0xFFA2, 16), (0x57, 0xFFA3, 16), (0x58, 0xFFA4, 16), (0x59, 0xFFA5, 16), (0x5A, 0xFFA6, 16),
    (0x61, 0x79, 7), (0x62, 0x7F7, 11), (0x63, 0xFFA7, 16), (0x64, 0xFFA8, 16), (0x65, 0xFFA9, 16),
    (0x66, 0xFFAA, 16), (0x67, 0xFFAB, 16), (0x68, 0xFFAC, 16), (0x69, 0xFFAD, 16), (0x6A, 0xFFAE, 16),
    (0x71, 0x7A, 7), (0x72, 0xFF0, 12), (0x73, 0xFFAF, 16), (0x74, 0xFFB0, 16), (0x75, 0xFFB1, 16),
    (0x76, 0xFFB2, 16), (0x77, 0xFFB3, 16), (0x78, 0xFFB4, 16), (0x79, 0xFFB5, 16), (0x7A, 0xFFB6, 16),
    (0x81, 0xF9, 8), (0x82, 0xFFB7, 16), (0x83, 0xFFB8, 16), (0x84, 0xFFB9, 16), (0x85, 0xFFBA, 16),
    (0x86, 0xFFBB, 16), (0x87, 0xFFBC, 16), (0x88, 0xFFBD, 16), (0x89, 0xFFBE, 16), (0x8A, 0xFFBF, 16),
    (0x91, 0x1F7, 9), (0x92, 0xFFC0, 16), (0x93, 0xFFC1, 16), (0x94, 0xFFC2, 16), (0x95, 0xFFC3, 16),
    (0x96, 0xFFC4, 16), (0x97, 0xFFC5, 16), (0x98, 0xFFC6, 16), (0x99, 0xFFC7, 16), (0x9A, 0xFFC8, 16),
    (0xA1, 0x1F8, 9), (0xA2, 0xFFC9, 16), (0xA3, 0xFFCA, 16), (0xA4, 0xFFCB, 16), (0xA5, 0xFFCC, 16),
    (0xA6, 0xFFCD, 16), (0xA7, 0xFFCE, 16), (0xA8, 0xFFCF, 16), (0xA9, 0xFFD0, 16), (0xAA, 0xFFD1, 16),
    (0xB1, 0x1F9, 9), (0xB2, 0xFFD2, 16), (0xB3, 0xFFD3, 16), (0xB4, 0xFFD4, 16), (0xB5, 0xFFD5, 16),
    (0xB6, 0xFFD6, 16), (0xB7, 0xFFD7, 16), (0xB8, 0xFFD8, 16), (0xB9, 0xFFD9, 16), (0xBA, 0xFFDA, 16),
    (0xC1, 0x1FA, 9), (0xC2, 0xFFDB, 16), (0xC3, 0xFFDC, 16), (0xC4, 0xFFDD, 16), (0xC5, 0xFFDE, 16),
    (0xC6, 0xFFDF, 16), (0xC7, 0xFFE0, 16), (0xC8, 0xFFE1, 16), (0xC9, 0xFFE2, 16), (0xCA, 0xFFE3, 16),
    (0xD1, 0x7F9, 11), (0xD2, 0xFFE4, 16), (0xD3, 0xFFE5, 16), (0xD4, 0xFFE6, 16), (0xD5, 0xFFE7, 16),
    (0xD6, 0xFFE8, 16), (0xD7, 0xFFE9, 16), (0xD8, 0xFFEA, 16), (0xD9, 0xFFEB, 16), (0xDA, 0xFFEC, 16),
    (0xE1, 0x3FE0, 14), (0xE2, 0xFFED, 16), (0xE3, 0xFFEE, 16), (0xE4, 0xFFEF, 16), (0xE5, 0xFFF0, 16),
    (0xE6, 0xFFF1, 16), (0xE7, 0xFFF2, 16), (0xE8, 0xFFF3, 16), (0xE9, 0xFFF4, 16), (0xEA, 0xFFF5, 16),
    (0xF1, 0x7FC1, 15), (0xF2, 0xFFF6, 16), (0xF3, 0xFFF7, 16), (0xF4, 0xFFF8, 16), (0xF5, 0xFFF9, 16),
    (0xF6, 0xFFFA, 16), (0xF7, 0xFFFB, 16), (0xF8, 0xFFFC, 16), (0xF9, 0xFFFD, 16), (0xFA, 0xFFFE, 16),
    (0xF0, 0x1F5, 9)
  )

  def createDenseTable(entries: Seq[(Int, Int, Int)]): Seq[UInt] = {
    val table = Array.fill(256)(0.U(24.W))
    for ((rs, code, len) <- entries) {
      if (rs >= 0 && rs < 256) {
        val payload = ((code << 8) | len).U(24.W)
        table(rs) = payload
      }
    }
    table.toSeq
  }
  
  val lumDenseTable = createDenseTable(lumAcEntries)
  val chrDenseTable = createDenseTable(chrAcEntries)
}

// ==================================================================
// DC Encoder
// ==================================================================

class HuffmanDcEncoder extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Valid(new Bundle {
      val value = SInt(12.W)
      val isLuminance = Bool()
    }))
    val out = Valid(new Bundle {
      val bits = UInt(16.W)
      val length = UInt(8.W)
    })
  })

  // Calculate Category
  val absValue = Mux(io.in.bits.value < 0.S, -io.in.bits.value, io.in.bits.value).asUInt
  val category = Wire(UInt(4.W))
  
  when(absValue === 0.U) { category := 0.U }
  .elsewhen(absValue <= 1.U) { category := 1.U }
  .elsewhen(absValue <= 3.U) { category := 2.U }
  .elsewhen(absValue <= 7.U) { category := 3.U }
  .elsewhen(absValue <= 15.U) { category := 4.U }
  .elsewhen(absValue <= 31.U) { category := 5.U }
  .elsewhen(absValue <= 63.U) { category := 6.U }
  .elsewhen(absValue <= 127.U) { category := 7.U }
  .elsewhen(absValue <= 255.U) { category := 8.U }
  .elsewhen(absValue <= 511.U) { category := 9.U }
  .elsewhen(absValue <= 1023.U) { category := 10.U }
  .otherwise { category := 11.U }

  // Huffman Codes
  val luminanceDcTable = VecInit(Seq(
    "b00".U(16.W), "b010".U(16.W), "b011".U(16.W), "b100".U(16.W),
    "b101".U(16.W), "b110".U(16.W), "b1110".U(16.W), "b11110".U(16.W),
    "b111110".U(16.W), "b1111110".U(16.W), "b11111110".U(16.W), "b111111110".U(16.W)
  ))

  val chrominanceDcTable = VecInit(Seq(
    "b00".U(16.W), "b01".U(16.W), "b10".U(16.W), "b110".U(16.W),
    "b1110".U(16.W), "b11110".U(16.W), "b111110".U(16.W), "b1111110".U(16.W),
    "b11111110".U(16.W), "b111111110".U(16.W), "b1111111110".U(16.W), "b11111111110".U(16.W)
  ))

  // Length Tables
  val lumiLengthTable = VecInit(Seq(
      2.U, 3.U, 3.U, 3.U, 3.U, 3.U, 4.U, 5.U, 6.U, 7.U, 8.U, 9.U
  ))

  val chromaLengthTable = VecInit(Seq(
      2.U, 2.U, 2.U, 3.U, 4.U, 5.U, 6.U, 7.U, 8.U, 9.U, 10.U, 11.U
  ))

  val selectedTable = Mux(io.in.bits.isLuminance, luminanceDcTable, chrominanceDcTable)
  val selectedLenTable = Mux(io.in.bits.isLuminance, lumiLengthTable, chromaLengthTable)

  io.out.bits.bits := selectedTable(category)
  io.out.bits.length := selectedLenTable(category)
  io.out.valid := io.in.valid
}

// ==================================================================
// AC Encoder (ROM-based Optimization) [Debug Version]
// ==================================================================
class HuffmanAcEncoder extends Module {
  val io = IO(new Bundle {
    val run = Input(UInt(4.W))        
    val size = Input(UInt(4.W))       
    val amplitude = Input(SInt(12.W)) 
    val isLuminance = Input(Bool())   
    val out = Output(new Bundle {
      val bits = UInt(16.W) 
      val length = UInt(8.W) 
    })
  })
  
  // Run + Size
  val runSizeIndex = Cat(io.run, io.size) // 8 bits
  
  val lumiRom = VecInit(HuffmanTables.lumDenseTable)
  val chromRom = VecInit(HuffmanTables.chrDenseTable)
  
  val lumiResult = lumiRom(runSizeIndex)
  val chromResult = chromRom(runSizeIndex)
  
  val finalResult = Mux(io.isLuminance, lumiResult, chromResult)

  val huffCode = finalResult(23, 8)
  val huffLen = finalResult(7, 0)

  // =======================================================
  //  VLI Calculate for Debug
  // =======================================================
  val vli = Wire(UInt(16.W))
  val absAmp = io.amplitude.abs.asUInt
  val mask = (1.U << io.size) - 1.U
  
  when(io.amplitude < 0.S) {
      vli := absAmp ^ mask 
  } .otherwise {
      vli := absAmp
  }

  io.out.bits := huffCode
  io.out.length := huffLen
}

// ==================================================================
// Stream Encoder
// ==================================================================
object State extends ChiselEnum {
    val idle, encodeDC, encodeAC, emitEOB, flush, finish = Value
}
  
class HuffmanStreamEncoder(p: JPEGParams) extends Module {
  val io = IO(new Bundle {
    val valid = Input(Bool()) 
    val isLuminance = Input(Bool())
    val dcDiff = Input(SInt(16.W)) 
    val acRLE = Input(Vec(p.maxOutRLE, SInt(16.W))) 
    val out = Valid(UInt(16.W)) 
    val done = Output(Bool())   
  })

  val dcEncoder = Module(new HuffmanDcEncoder)
  val acEncoder = Module(new HuffmanAcEncoder) 

  val state = RegInit(State.idle) 
  val r_dcDiff = Reg(SInt(16.W))
  val r_acRLE = Reg(Vec(p.maxOutRLE, SInt(16.W)))
  val r_isLuma = RegInit(true.B)
  val idx = Reg(UInt((log2Ceil(p.maxOutRLE) + 1).W))
  
  val bitBuffer = RegInit(0.U(64.W)) 
  val bitCount = RegInit(0.U(8.W)) 

  def calcVLI(value: SInt): (UInt, UInt, UInt) = {
    val absVal = value.abs.asUInt
    val vliBits = Wire(UInt(16.W))
    val size = Wire(UInt(4.W))
    when(absVal === 0.U) { size := 0.U }
    .elsewhen(absVal < 2.U) { size := 1.U }
    .elsewhen(absVal < 4.U) { size := 2.U }
    .elsewhen(absVal < 8.U) { size := 3.U }
    .elsewhen(absVal < 16.U) { size := 4.U }
    .elsewhen(absVal < 32.U) { size := 5.U }
    .elsewhen(absVal < 64.U) { size := 6.U }
    .elsewhen(absVal < 128.U) { size := 7.U }
    .elsewhen(absVal < 256.U) { size := 8.U }
    .elsewhen(absVal < 512.U) { size := 9.U }
    .elsewhen(absVal < 1024.U) { size := 10.U }
    .otherwise { size := 11.U }

    when(value >= 0.S) { vliBits := absVal } 
    .otherwise { vliBits := (value - 1.S).asUInt }
    val mask = (1.U << size) - 1.U
    (size, vliBits & mask, size)
  }

  dcEncoder.io.in.valid := false.B
  dcEncoder.io.in.bits.value := 0.S
  dcEncoder.io.in.bits.isLuminance := r_isLuma
  
  acEncoder.io.run := 0.U
  acEncoder.io.size := 0.U
  acEncoder.io.amplitude := 0.S 
  acEncoder.io.isLuminance := r_isLuma 

  io.out.valid := false.B
  io.out.bits := 0.U
  io.done := (state === State.finish)

  val needPop = bitCount >= 16.U
  val nextCountPop = bitCount - 16.U
  val outWord = (bitBuffer >> nextCountPop).asUInt(15, 0)
  val nextBufferPop = bitBuffer & ((1.U << nextCountPop) - 1.U)

  when(needPop) {
    io.out.valid := true.B
    io.out.bits := outWord
    bitBuffer := nextBufferPop
    bitCount := nextCountPop
    // printf("[HW-Huff-Pop] Output: %x | Rem: %d\n", outWord, nextCountPop)
  }

  val currentBuffer = Mux(needPop, nextBufferPop, bitBuffer)
  val currentCount  = Mux(needPop, nextCountPop, bitCount)

  switch(state) {
    is(State.idle) {
      when(io.valid) {
        r_dcDiff := io.dcDiff
        r_acRLE := io.acRLE
        r_isLuma := io.isLuminance 
        idx := 0.U
        state := State.encodeDC
        
        // printf("\n[HW-Huff] Start Block. Luma=%d, DC=%d\n", io.isLuminance, io.dcDiff)
      }
    }
    
    is(State.encodeDC) {
      dcEncoder.io.in.valid := true.B
      dcEncoder.io.in.bits.value := r_dcDiff
      
      val (size, vliVal, vliLen) = calcVLI(r_dcDiff)
      val huffCode = dcEncoder.io.out.bits.bits
      val huffLen = dcEncoder.io.out.bits.length
      val totalLen = huffLen + vliLen
      
      bitBuffer := (currentBuffer << totalLen) | (huffCode << vliLen) | vliVal 
      bitCount := currentCount + totalLen
      
      state := State.encodeAC
    }

    is(State.encodeAC) {
      when(idx >= (p.maxOutRLE.U - 2.U)) {
        state := State.emitEOB
      } .otherwise {
        val run = r_acRLE(idx)
        val value = r_acRLE(idx + 1.U)
        
        when(run === 0.S && value === 0.S) {
          state := State.emitEOB
        } .otherwise {
          val (size, vliVal, vliLen) = calcVLI(value)
          
          acEncoder.io.run := run.asUInt
          acEncoder.io.size := size
          acEncoder.io.amplitude := value 
          
          val huffCode = acEncoder.io.out.bits
          val huffLen = acEncoder.io.out.length
          val totalLen = huffLen + vliLen
          
          bitBuffer := (currentBuffer << totalLen) | (huffCode << vliLen) | vliVal
          bitCount := currentCount + totalLen
          
          idx := idx + 2.U 
        }
      }
    }

    is(State.emitEOB) {
        // EOB is Run=0, Size=0
        acEncoder.io.run := 0.U
        acEncoder.io.size := 0.U 
        
        val huffCode = acEncoder.io.out.bits
        val huffLen = acEncoder.io.out.length
        
        // printf("[HW-Huff] Emit EOB (Code=%x, Len=%d)\n", huffCode, huffLen)

        bitBuffer := (currentBuffer << huffLen) | huffCode
        bitCount := currentCount + huffLen
        
        state := State.flush
    }

    is(State.flush) {
      
      when(bitCount >= 16.U) {
         // Do nothing, let global pop logic drain the buffer
         // Stay in State.flush
      } .elsewhen(bitCount > 0.U) {
         io.out.valid := true.B
         
         val shift = 16.U - bitCount
         val leftAligned = (bitBuffer << shift)(15, 0)
         val padMask = (1.U << shift) - 1.U
         val finalWord = leftAligned | padMask
         
         io.out.bits := finalWord
         
        //  printf("[HW-Huff-Pad] Padding: %x (Count=%d)\n", finalWord, bitCount)
         
         bitCount := 0.U
         state := State.finish
      } .otherwise {
         state := State.finish
      }
    }

    is(State.finish) {
       state := State.idle
    }
  }
}

// ==================================================================
// DC Decoder 
// ==================================================================
class HuffmanDcDecoder extends Module {
  val io = IO(new Bundle {
    val in = new Bundle {
      val bits = Input(UInt(16.W))
      val length = Input(UInt(8.W))
      val isLuminance = Input(Bool())
    }
    val out = new Bundle {
      val category = Output(UInt(4.W))
      val success = Output(Bool())
    }
  })
  
  val luminanceDcTable = VecInit(Seq(
    "b00".U(16.W), "b010".U(16.W), "b011".U(16.W), "b100".U(16.W),
    "b101".U(16.W), "b110".U(16.W), "b1110".U(16.W), "b11110".U(16.W),
    "b111110".U(16.W), "b1111110".U(16.W), "b11111110".U(16.W), "b111111110".U(16.W)
  ))

  val chrominanceDcTable = VecInit(Seq(
    "b00".U(16.W), "b01".U(16.W), "b10".U(16.W), "b110".U(16.W),
    "b1110".U(16.W), "b11110".U(16.W), "b111110".U(16.W), "b1111110".U(16.W),
    "b11111110".U(16.W), "b111111110".U(16.W), "b1111111110".U(16.W), "b11111111110".U(16.W)
  ))

  val lumiLengthTable = VecInit(Seq(2.U, 3.U, 3.U, 3.U, 3.U, 3.U, 4.U, 5.U, 6.U, 7.U, 8.U, 9.U))
  val chromaLengthTable = VecInit(Seq(2.U, 2.U, 2.U, 3.U, 4.U, 5.U, 6.U, 7.U, 8.U, 9.U, 10.U, 11.U))

  val selectedTable = Mux(io.in.isLuminance, luminanceDcTable, chrominanceDcTable)
  val selectedLenTable = Mux(io.in.isLuminance, lumiLengthTable, chromaLengthTable)

  io.out.category := 0.U
  io.out.success := false.B

  for (i <- 0 until 12) {
    when(io.in.bits === selectedTable(i) && io.in.length === selectedLenTable(i)) {
       io.out.category := i.U
       io.out.success := true.B
    }
  }
}

// ==================================================================
// AC Decoder 
// ==================================================================
class HuffmanAcDecoder extends Module{
  val io = IO(new Bundle {
    val in = new Bundle {
      val bits = Input(UInt(16.W))
      val length = Input(UInt(8.W))
      val isLuminance = Input(Bool())
    }
    val out = new Bundle {
      val run = Output(UInt(4.W))
      val size = Output(UInt(4.W))
      val success = Output(Bool())
    }
  })

  // Create Decoder Mappings (Inverse of Encoder)
  val lumiDecMapping = HuffmanTables.lumAcEntries.map { case (rs, code, len) =>
    ((code << 8) | len).U -> ((rs << 1) | 1).U(9.W)
  }
  
  val chromDecMapping = HuffmanTables.chrAcEntries.map { case (rs, code, len) =>
    ((code << 8) | len).U -> ((rs << 1) | 1).U(9.W)
  }

  // Lookup using MuxLookup
  val key = ((io.in.bits << 8) | io.in.length).asUInt
  val lumiRes = MuxLookup(key, 0.U(9.W))(lumiDecMapping)
  val chromRes = MuxLookup(key, 0.U(9.W))(chromDecMapping)
  
  val res = Mux(io.in.isLuminance, lumiRes, chromRes)

  // Unpack
  io.out.success := res(0)
  val runSize = res(8, 1)
  io.out.run := runSize(7, 4)
  io.out.size := runSize(3, 0)
}

// ==================================================================
// Stream Decoder 
// ==================================================================
object StreamState extends ChiselEnum {
  val idle, searchDC, readDC, searchAC, readAC = Value
}

class HuffmanStreamDecoder(p: JPEGParams) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Valid(Bool()))
    val isLuminance = Input(Bool()) 
    
    val outDC = Valid(SInt(12.W))
    val outAC = Valid(new Bundle {
      val run = UInt(4.W)
      val value = SInt(12.W)
    })
    val endOfBlock = Output(Bool())
    val requestAlignment = Output(Bool())
  })

  val dcDecoder = Module(new HuffmanDcDecoder)
  val acDecoder = Module(new HuffmanAcDecoder)

  val r_isLuma = RegInit(true.B) 

  val buffer = RegInit(0.U(32.W)) 
  val count = RegInit(0.U(6.W))  
  
  val nextBuffer = Wire(UInt(32.W))
  val nextCount = Wire(UInt(6.W))
  
  nextBuffer := buffer
  nextCount := count

  val state = RegInit(StreamState.idle) 
  val acCounter = RegInit(0.U(6.W)) 
  val searchLen = RegInit(1.U(5.W)) 
  
  val tempCategory = RegInit(0.U(4.W))
  val tempRun = Reg(UInt(4.W))

  io.outDC.valid := false.B
  io.outDC.bits := 0.S
  io.outAC.valid := false.B
  io.outAC.bits.run := 0.U
  io.outAC.bits.value := 0.S
  io.endOfBlock := false.B
  
  io.requestAlignment := false.B

  // Masking Logic
  val currentCode = Wire(UInt(16.W))
  currentCode := 0.U
  when(count >= searchLen) {
      val rawShifted = buffer >> (count - searchLen)
      val mask = (1.U << searchLen) - 1.U
      currentCode := rawShifted & mask
  }

  // Default connections
  dcDecoder.io.in.bits := currentCode
  dcDecoder.io.in.length := searchLen
  dcDecoder.io.in.isLuminance := r_isLuma

  acDecoder.io.in.bits := currentCode
  acDecoder.io.in.length := searchLen
  acDecoder.io.in.isLuminance := r_isLuma

  // Debug Force Override in searchDC
  when(state === StreamState.searchDC) {
      r_isLuma := io.isLuminance
      dcDecoder.io.in.isLuminance := io.isLuminance 
  }

  switch(state) {
    is(StreamState.idle) {
      when(io.in.valid) {
        r_isLuma := io.isLuminance
        state := StreamState.searchDC
        searchLen := 1.U
        tempCategory := 0.U
      }
    }

    is(StreamState.searchDC) {
      when(count >= searchLen) { 
        when(dcDecoder.io.out.success) {
           val cat = dcDecoder.io.out.category
           nextCount := count - searchLen 
           nextBuffer := buffer & ((1.U << (count - searchLen)) - 1.U) 
           
           tempCategory := cat
           
           when (cat === 0.U) {
             io.outDC.valid := true.B
             io.outDC.bits := 0.S
             state := StreamState.searchAC 
             acCounter := 0.U
             searchLen := 1.U 
           } .otherwise {
             state := StreamState.readDC
           }
        } .otherwise {
           when(searchLen < 16.U) {
             searchLen := searchLen + 1.U
           }
        }
      }
    }
 
    is(StreamState.readDC) {
      when(count >= tempCategory) {
        val rawBits = buffer >> (count - tempCategory)
        val mask = (1.U << tempCategory) - 1.U
        val vliBits = rawBits & mask 
        
        val diffVal = Wire(SInt(12.W))
        when(tempCategory === 0.U) {
            diffVal := 0.S
        } .otherwise {
            val shiftAmount = tempCategory - 1.U
            val msb = (vliBits >> shiftAmount)(0)
            when(msb) { diffVal := vliBits.asSInt } 
            .otherwise { 
              val negVal = vliBits.zext - mask.zext
              diffVal := negVal.asSInt
            }
        }

        io.outDC.valid := true.B
        io.outDC.bits := diffVal

        // printf("[HW-Debug] DC Decoded: Val=%d (Hex=%x), UsingLumaTable=%d\n", diffVal, diffVal.asUInt, r_isLuma)

        nextCount := count - tempCategory
        nextBuffer := buffer & ((1.U << (count - tempCategory)) - 1.U)

        state := StreamState.searchAC
        acCounter := 0.U
        searchLen := 1.U
      }
    }

    is(StreamState.searchAC) {
       when(count >= searchLen) {
         when(acDecoder.io.out.success) {
            val run = acDecoder.io.out.run
            val size = acDecoder.io.out.size
            
            nextCount := count - searchLen
            nextBuffer := buffer & ((1.U << (count - searchLen)) - 1.U)

            when (run === 0.U && size === 0.U) {
              // printf("[HW-Huff] EOB Detected! Requesting Alignment.\n") 
              io.endOfBlock := true.B
              io.requestAlignment := true.B
              
              state := StreamState.searchDC
  
              nextCount := 0.U
              nextBuffer := 0.U
              searchLen := 1.U 
            } .otherwise {
              tempRun := run
              tempCategory := size 
              state := StreamState.readAC
            }
         } .otherwise {
            when(searchLen >= 16.U) {
              // printf("[HW-Huff] Padding detected (No match > 16 bits). Forcing EOB.\n")
              io.endOfBlock := true.B
              io.requestAlignment := true.B 
              state := StreamState.searchDC
              nextCount := 0.U 
              nextBuffer := 0.U
              searchLen := 1.U
            } .otherwise {
              searchLen := searchLen + 1.U
            }
         }
       }
    }

    is(StreamState.readAC) {
       when(count >= tempCategory) {
         val rawBits = buffer >> (count - tempCategory)
         val mask = (1.U << tempCategory) - 1.U
         val vliBits = rawBits & mask
         
         val acVal = Wire(SInt(12.W))
         when(tempCategory === 0.U) {
            acVal := 0.S
         } .otherwise {
             val shiftAmount = tempCategory - 1.U
             val msb = (vliBits >> shiftAmount)(0)
             when(msb) { acVal := vliBits.asSInt } 
             .otherwise {
               val negVal = vliBits.zext - mask.zext
               acVal := negVal.asSInt
             }
         }
         
         io.outAC.valid := true.B
         io.outAC.bits.run := tempRun
         io.outAC.bits.value := acVal
         
         nextCount := count - tempCategory
         nextBuffer := buffer & ((1.U << (count - tempCategory)) - 1.U)
         
         acCounter := acCounter + 1.U

         when (acCounter === 62.U) {
            state := StreamState.searchDC
            io.endOfBlock := true.B
         } .otherwise {
            state := StreamState.searchAC
         }
         searchLen := 1.U 
       }
    }
  }

  when(io.in.valid) { 
    buffer := (nextBuffer << 1) | io.in.bits.asUInt
    count := nextCount + 1.U
  } .otherwise {
    buffer := nextBuffer
    count := nextCount
  }
}