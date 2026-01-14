package jpeg

import chisel3._
import chisel3.util._

// ==================================================================
// 1. Huffman Bridge 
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
// 2. Bytes To Word Buffer 
// ==================================================================
class BytesToWordBuffer extends Module {
    val io = IO(new Bundle {
        val byteIn = Flipped(Decoupled(UInt(8.W))) 
        val wordOut = Valid(UInt(16.W))
        val serializerReady = Input(Bool())
    })

    val highByte = Reg(UInt(8.W))
    val hasHigh = RegInit(false.B)

    io.byteIn.ready := false.B
    io.wordOut.valid := false.B
    io.wordOut.bits := 0.U

    when(!hasHigh) {
        io.byteIn.ready := true.B
        when(io.byteIn.valid) {
            highByte := io.byteIn.bits
            hasHigh := true.B
        }
    } .otherwise {
        when(io.serializerReady) {
            io.byteIn.ready := true.B 
            when(io.byteIn.valid) {
                io.wordOut.valid := true.B
                io.wordOut.bits := (highByte << 8) | io.byteIn.bits
                hasHigh := false.B 
            }
        }
    }
}

// ==================================================================
// 3. Top Module: JPEG Decode Chisel 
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

    // 2. Data Queue 
    val dataQueue = Module(new Queue(UInt(8.W), 2048))
    dataQueue.io.enq.valid := parser.io.out.valid
    dataQueue.io.enq.bits := parser.io.out.bits

    // 3. Serializer
    val serializer = Module(new WordToBitSerializer)

    // 4. Merger
    val merger = Module(new BytesToWordBuffer)
    merger.io.byteIn <> dataQueue.io.deq 
    merger.io.serializerReady := serializer.io.ready
    serializer.io.in := merger.io.wordOut

    // 5. Huffman Decoder
    val huffman = Module(new HuffmanStreamDecoder(p))
    huffman.io.in := serializer.io.out
    
    // EOB 
    serializer.io.flush := huffman.io.requestAlignment

    io.dbg_huffman_dc := huffman.io.outDC
    io.dbg_huffman_ac := huffman.io.outAC

    // ==========================================================
    // Component Control Logic
    // ==========================================================
    val componentCounter = RegInit(0.U(2.W)) 
    val nextComponent = Wire(UInt(2.W))

    when(componentCounter === 2.U) { 
        nextComponent := 0.U 
    } .otherwise { 
        nextComponent := componentCounter + 1.U 
    }

    when(huffman.io.endOfBlock) {
        componentCounter := nextComponent
        // printf("[HW-Ctrl] Block Finished! Switching from %d to %d\n", componentCounter, nextComponent)
    }

    val effectiveComponentForHuffman = Mux(huffman.io.endOfBlock, nextComponent, componentCounter)
    
    huffman.io.isLuminance := (effectiveComponentForHuffman === 0.U)
    io.dbg_component := effectiveComponentForHuffman

    // 6. Bridge
    val bridge = Module(new HuffmanBridge(p))
    bridge.io.inDC := huffman.io.outDC
    bridge.io.inAC := huffman.io.outAC
    bridge.io.endOfBlock := huffman.io.endOfBlock

    // ==================================================================
    // 7. RLE Decoder Wrapper (Fix: Empty Block + Busy Wait)
    // ==================================================================
    
    val rawRleValid  = bridge.io.rleData.valid
    val rawRleLength = bridge.io.rleData.bits.length
    val rawRleData   = bridge.io.rleData.bits.data
    
    val isEmptyBlock = (rawRleLength === 0.U)
    
    class RlePacket extends Bundle {
        val data = Vec(p.maxOutRLE, SInt(16.W))
        val length = UInt(8.W)
    }
    
    val patchedPacket = Wire(new RlePacket)
    
    patchedPacket.length := Mux(isEmptyBlock, 2.U, rawRleLength)
    patchedPacket.data   := rawRleData
    when(isEmptyBlock) {
        patchedPacket.data(0) := 0.S
        patchedPacket.data(1) := 0.S
    }

    val rleQueue = Module(new Queue(new RlePacket, 4))
    
    rleQueue.io.enq.valid := rawRleValid
    rleQueue.io.enq.bits  := patchedPacket
    
    val rle = Module(new RLEChiselDecode(p))
    
    val rleIsBusy = RegInit(false.B)
    
    when(rle.io.in.valid) {
        rleIsBusy := true.B
    } .elsewhen(rle.io.out.valid) {
        rleIsBusy := false.B
    }

    rleQueue.io.deq.ready := !rleIsBusy
    
    rle.io.in.valid := rleQueue.io.deq.fire
    rle.io.in.bits.length := rleQueue.io.deq.bits.length
    rle.io.in.bits.data   := rleQueue.io.deq.bits.data

    io.dbg_rle_out.valid := rle.io.out.valid
    io.dbg_rle_out.bits := rle.io.out.bits

    // 8. DPCM (Delta Decoding)
    val delta = Module(new DeltaChiselDecode(p))
    
    val dcAccumulatorY  = RegInit(0.S(16.W))
    val dcAccumulatorCb = RegInit(0.S(16.W))
    val dcAccumulatorCr = RegInit(0.S(16.W))
    
    val currentAbsDC = Wire(SInt(16.W))
    currentAbsDC := 0.S

    when(bridge.io.rleData.valid) {
        val diff = bridge.io.dcDiffOut
        when(componentCounter === 0.U) { 
             val newDC = dcAccumulatorY + diff
             dcAccumulatorY := newDC
             currentAbsDC := newDC
             printf("[HW-DPCM] Y Update: Prev=%d + Diff=%d = NewDC=%d\n", dcAccumulatorY, diff, newDC)
        } .elsewhen(componentCounter === 1.U) { 
             val newDC = dcAccumulatorCb + diff
             dcAccumulatorCb := newDC
             currentAbsDC := newDC
             printf("[HW-DPCM] Cb Update: Prev=%d + Diff=%d = NewDC=%d\n", dcAccumulatorCb, diff, newDC)
        } .otherwise { 
             val newDC = dcAccumulatorCr + diff
             dcAccumulatorCr := newDC
             currentAbsDC := newDC
             printf("[HW-DPCM] Cr Update: Prev=%d + Diff=%d = NewDC=%d\n", dcAccumulatorCr, diff, newDC)
        }
    }

    val dcQueue = Module(new Queue(SInt(16.W), 8))
    
    dcQueue.io.enq.valid := bridge.io.rleData.valid
    dcQueue.io.enq.bits := currentAbsDC  
    

    dcQueue.io.deq.ready := rle.io.out.valid
    
    delta.io.in.valid := rle.io.out.valid
    delta.io.in.bits.data := rle.io.out.bits
    
    when(rle.io.out.valid) {
        delta.io.in.bits.data(0) := dcQueue.io.deq.bits
    }

    io.dbg_delta_out.valid := delta.io.out.valid
    io.dbg_delta_out.bits := delta.io.out.bits

    // 9. Inverse ZigZag
    val invZigZag = Module(new InverseZigZagChisel(p))
    
    invZigZag.io.in.valid := delta.io.out.valid
    invZigZag.io.in.bits.zigzagIn := delta.io.out.bits
    
    io.dbg_zigzag_out.valid := invZigZag.io.matrixOut.valid
    io.dbg_zigzag_out.bits := invZigZag.io.matrixOut.bits

    // [Backend Component Tracker] 
    val backendComponentCounter = RegInit(0.U(2.W)) 
    when(invZigZag.io.matrixOut.valid) {
        when(backendComponentCounter === 2.U) {
            backendComponentCounter := 0.U
        } .otherwise {
            backendComponentCounter := backendComponentCounter + 1.U
        }
    }

    // ==================================================================
    // [RESTORED] Dequantization and IDCT
    // ==================================================================

    val quantTableY = VecInit(p.getQuantTableLuminance.map(row => VecInit(row.map(_.S(12.W)))))
    val quantTableC = VecInit(p.getQuantTableChroma.map(row => VecInit(row.map(_.S(12.W)))))

    val quantQueue = Module(new Queue(new Bundle {
        val data = Vec(p.numRows, Vec(p.numCols, SInt(16.W)))
        val compId = UInt(2.W) 
    }, 4))

    quantQueue.io.enq.valid := invZigZag.io.matrixOut.valid
    quantQueue.io.enq.bits.data := invZigZag.io.matrixOut.bits
    quantQueue.io.enq.bits.compId := backendComponentCounter

    // 10. Inverse Quantization
    val invQuant = Module(new InverseQuantizationChisel(p))
    
    val isQuantBusy = RegInit(false.B)
    
    quantQueue.io.deq.ready := !isQuantBusy 
    
    invQuant.io.in.valid := quantQueue.io.deq.valid && !isQuantBusy
    invQuant.io.in.bits.data := quantQueue.io.deq.bits.data
    
    when(quantQueue.io.deq.bits.compId === 0.U) {
        invQuant.io.quantTable := quantTableY
    } .otherwise {
        invQuant.io.quantTable := quantTableC
    }

    when(invQuant.io.in.valid) {
        isQuantBusy := true.B
    }
    when(invQuant.io.out.valid) {
        isQuantBusy := false.B
    }

    io.dbg_quant_out := invQuant.io.out

    // 11. Inverse DCT
    val idct = Module(new IDCTChisel)
    idct.io.in.valid := invQuant.io.out.valid
    
    idct.io.in.bits.matrixIn := VecInit(invQuant.io.out.bits.map(row => 
        VecInit(row.map(elem => elem.asSInt)) 
    ))
    io.dbg_idct_out := idct.io.idctOut

    // 12. Output Mapping
    io.pixelOut.valid := idct.io.idctOut.valid
    for(r <- 0 until 8) {
        for(c <- 0 until 8) {
             io.pixelOut.bits(r)(c) := idct.io.idctOut.bits(r)(c)
        }
    }

    // ==================================================================
    // [DEBUG PROBES]
    // ==================================================================
    // when(bridge.io.rleData.valid) {
    //     printf("\n[HW-Probe] 1. Bridge sent Block to Queue (Comp=%d, Len=%d)\n", 
    //         componentCounter, bridge.io.rleData.bits.length)
    //     when(bridge.io.rleData.bits.length === 0.U) {
    //          printf("[HW-Probe] -> Empty Block detected. PATCHING active.\n")
    //     }
    // }
    
    // when(rle.io.in.valid) {
    //     printf("[HW-Probe] 1b. RLE Queue Dequeue -> Feeding RLE Module\n")
    // }

    // when(rle.io.out.valid) {
    //     printf("[HW-Probe] 2. RLE Output Valid\n")
    // }

    // when(idct.io.idctOut.valid) {
    //     printf("[HW-Probe] 4. IDCT Finished Block\n")
    // }
}