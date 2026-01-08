package jpeg

import chisel3._
import chisel3.util._

// ==================================================================
// Huffman Bridge (膠水模組：連接 Huffman 與 RLE)
// ==================================================================
class HuffmanBridge(p: JPEGParams) extends Module {
    val io = IO(new Bundle {
        val inDC = Flipped(Valid(SInt(16.W)))
        val inAC = Flipped(Valid(new Bundle {
             val run = UInt(4.W)
             val value = SInt(16.W)
        }))
        val endOfBlock = Input(Bool())

        val rleData = Valid(new Bundle {
             val data = Vec(p.maxOutRLE, SInt(16.W))
             val length = UInt(8.W)
        })
        val dcDiffOut = Output(SInt(16.W))
    })

    val buffer = Reg(Vec(p.maxOutRLE, SInt(16.W)))
    val idx = RegInit(0.U(8.W))
    val dcStored = RegInit(0.S(16.W))

    when(io.inDC.valid) { dcStored := io.inDC.bits }

    when(io.inAC.valid) {
        when(idx < (p.maxOutRLE - 2).U) {
            buffer(idx) := io.inAC.bits.run.asSInt
            buffer(idx + 1.U) := io.inAC.bits.value
            idx := idx + 2.U
        }
    }

    io.rleData.valid := false.B
    io.rleData.bits.length := idx
    io.rleData.bits.data := buffer
    io.dcDiffOut := dcStored

    when(io.endOfBlock) {
        io.rleData.valid := true.B
        idx := 0.U 
    }
}

// ==================================================================
// Top Module: JPEG Decode Chisel (Full Pipeline Final Version)
// ==================================================================
class JPEGDecodeChisel(p: JPEGParams) extends Module {
    val io = IO(new Bundle {
        val streamIn = Flipped(Valid(UInt(8.W)))
        val pixelOut = Valid(Vec(p.givenRows, Vec(p.givenCols, SInt(9.W))))
        
        // --- Debug IOs ---
        val dbg_state        = Output(UInt(3.W))
        val dbg_parser_out   = Output(Valid(UInt(8.W))) 
        val dbg_huffman_dc   = Output(Valid(SInt(16.W))) 
        val dbg_huffman_ac   = Output(Valid(new Bundle { val run = UInt(4.W); val value = SInt(16.W) }))
        val dbg_rle_out      = Output(Valid(Vec(p.totalElements, SInt(16.W))))
        val dbg_delta_out    = Output(Valid(Vec(p.totalElements, SInt(16.W))))
        
        val dbg_zigzag_out   = Output(Valid(Vec(p.numRows, Vec(p.numCols, SInt(16.W)))))
        val dbg_quant_out    = Output(Valid(Vec(p.numRows, Vec(p.numCols, SInt(32.W)))))
        val dbg_idct_out     = Output(Valid(Vec(8, Vec(8, SInt(9.W)))))
        
        val dbg_component    = Output(UInt(2.W))
    })

    // 1. Marker Parser
    val parser = Module(new MarkerParser)
    parser.io.in := io.streamIn
    io.dbg_state := parser.io.debugState
    io.dbg_parser_out := parser.io.out

    // 2. Serializer
    val serializer = Module(new ByteToBitSerializer)
    when(serializer.io.ready) {
        serializer.io.in.valid := parser.io.out.valid
        serializer.io.in.bits := parser.io.out.bits
    } .otherwise {
        serializer.io.in.valid := false.B
        serializer.io.in.bits := 0.U
    }

    // 3. Huffman Decoder
    val huffman = Module(new HuffmanStreamDecoder(p))
    huffman.io.in := serializer.io.out
    
    io.dbg_huffman_dc := huffman.io.outDC
    io.dbg_huffman_ac := huffman.io.outAC

    // Component Control
    val componentCounter = RegInit(0.U(2.W))
    when(huffman.io.endOfBlock) {
        when(componentCounter === 2.U) { 
            componentCounter := 0.U 
        } .otherwise { 
            componentCounter := componentCounter + 1.U 
        }
    }
    huffman.io.isLuminance := (componentCounter === 0.U)
    io.dbg_component := componentCounter

    // 4. Bridge
    val bridge = Module(new HuffmanBridge(p))
    bridge.io.inDC := huffman.io.outDC
    bridge.io.inAC := huffman.io.outAC
    bridge.io.endOfBlock := huffman.io.endOfBlock

    // 5. RLE Decoder
    val rle = Module(new RLEChiselDecode(p))
    rle.io.in := bridge.io.rleData
    io.dbg_rle_out.valid := rle.io.out.valid
    io.dbg_rle_out.bits := rle.io.out.bits

    // 6. Delta Decoder (DPCM)
    val delta = Module(new DeltaChiselDecode(p))
    val processingDCDiff = RegInit(0.S(16.W))
    when(bridge.io.rleData.valid) { processingDCDiff := bridge.io.dcDiffOut }
    
    delta.io.in.valid := rle.io.out.valid
    delta.io.in.bits.data := rle.io.out.bits
    when(rle.io.out.valid) { delta.io.in.bits.data(0) := processingDCDiff }

    io.dbg_delta_out.valid := delta.io.out.valid
    io.dbg_delta_out.bits := delta.io.out.bits

    // ==================================================================
    // 7. Inverse ZigZag
    // [回復] 直接連接 Delta 的 Output，不需要 PISO 也不需要 Buffer
    // ==================================================================
    val invZigZag = Module(new InverseZigZagChisel(p))
    
    invZigZag.io.in.valid := delta.io.out.valid
    invZigZag.io.in.bits.zigzagIn := delta.io.out.bits // 直接並列對接
    
    io.dbg_zigzag_out.valid := invZigZag.io.matrixOut.valid
    io.dbg_zigzag_out.bits := invZigZag.io.matrixOut.bits

    // 8. Inverse Quantization
    val invQuant = Module(new InverseQuantizationChisel(p))
    invQuant.io.in.valid := invZigZag.io.matrixOut.valid
    invQuant.io.in.bits.data := invZigZag.io.matrixOut.bits 
    
    val quantTableY = VecInit(p.getQuantTable.map(row => VecInit(row.map(_.S(12.W)))))
    val quantTableC = VecInit(p.getQuantTableChroma.map(row => VecInit(row.map(_.S(12.W)))))
    
    when(componentCounter === 0.U) {
        invQuant.io.quantTable := quantTableY 
    } .otherwise {
        invQuant.io.quantTable := quantTableC 
    }
    
    io.dbg_quant_out := invQuant.io.out

    // 9. Inverse DCT
    val idct = Module(new IDCTChisel)
    idct.io.in.valid := invQuant.io.out.valid
    idct.io.in.bits.matrixIn := VecInit(invQuant.io.out.bits.map(row => 
        VecInit(row.map(elem => elem.asSInt)) 
    ))
    
    io.dbg_idct_out := idct.io.idctOut

    // 10. Output Mapping
    io.pixelOut.valid := idct.io.idctOut.valid
    for(r <- 0 until 8) {
        for(c <- 0 until 8) {
             io.pixelOut.bits(r)(c) := idct.io.idctOut.bits(r)(c)
        }
    }
}