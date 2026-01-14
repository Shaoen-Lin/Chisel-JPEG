package jpeg

import chisel3._
import chisel3.util._
import chisel3.stage.{ChiselStage, ChiselGeneratorAnnotation}
import firrtl.options.TargetDirAnnotation 

class JPEGEncodeChisel(p: JPEGParams) extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(new Bundle {
            val yComponent = Input(Vec(p.givenRows, Vec(p.givenCols, SInt(9.W))))
            val cbComponent = Input(Vec(p.givenRows, Vec(p.givenCols, SInt(9.W))))
            val crComponent = Input(Vec(p.givenRows, Vec(p.givenCols, SInt(9.W))))
        }))
        val dctOutY = Output(Vec(8, Vec(8, SInt(32.W))))
        val quantOutY = Output(Vec(p.numRows, Vec(p.numCols, SInt(32.W))))
        val zigzagOutY = Output(Vec(p.totalElements, SInt(32.W)))
        val encodedRLEY = Output(Vec(p.maxOutRLE, SInt(16.W)))
        val encodedDeltaY = Output(Vec(p.totalElements, SInt(16.W)))
        
        val dctOutCb = Output(Vec(8, Vec(8, SInt(32.W))))
        val quantOutCb = Output(Vec(p.numRows, Vec(p.numCols, SInt(32.W))))
        val zigzagOutCb = Output(Vec(p.totalElements, SInt(32.W)))
        val encodedRLECb = Output(Vec(p.maxOutRLE, SInt(16.W)))
        val encodedDeltaCb = Output(Vec(p.totalElements, SInt(16.W)))

        val dctOutCr = Output(Vec(8, Vec(8, SInt(32.W))))
        val quantOutCr = Output(Vec(p.numRows, Vec(p.numCols, SInt(32.W))))
        val zigzagOutCr = Output(Vec(p.totalElements, SInt(32.W)))
        val encodedRLECr = Output(Vec(p.maxOutRLE, SInt(16.W)))
        val encodedDeltaCr = Output(Vec(p.totalElements, SInt(16.W)))
        
        val bitstreamY = Valid(UInt(16.W))
        val bitstreamCb = Valid(UInt(16.W))
        val bitstreamCr = Valid(UInt(16.W))

        val doneY = Output(Bool())
        val doneCb = Output(Bool())
        val doneCr = Output(Bool())
    })

    // === Y Channel ===
    val dctModuleY = Module(new DCTChisel)
    val quantModuleY = Module(new QuantizationChisel(p.copy(qtChoice = 1)))
    val zigzagModuleY = Module(new ZigZagChisel(p))
    val huffmanY = Module(new HuffmanStreamEncoder(p))

    dctModuleY.io.in.valid := io.in.valid
    dctModuleY.io.in.bits.matrixIn := io.in.bits.yComponent
    quantModuleY.io.in.valid := dctModuleY.io.dctOut.valid
    quantModuleY.io.in.bits.data := dctModuleY.io.dctOut.bits
    quantModuleY.io.quantTable := VecInit(p.getQuantTable.map(row => VecInit(row.map(_.S(12.W)))))
    zigzagModuleY.io.in.valid := quantModuleY.io.out.valid
    zigzagModuleY.io.in.bits.matrixIn := quantModuleY.io.out.bits
    
    val rleY = Module(new RLEChiselEncode(p))
    val deltaY = Module(new DeltaChiselEncode(p))
    
    val zigzagY_valid_prev = RegNext(zigzagModuleY.io.zigzagOut.valid, false.B)
    val zigzagY_valid_edge = zigzagModuleY.io.zigzagOut.valid && !zigzagY_valid_prev
    
    rleY.io.in.valid := zigzagY_valid_edge
    rleY.io.in.bits.data := zigzagModuleY.io.zigzagOut.bits
    deltaY.io.in.valid := zigzagY_valid_edge
    deltaY.io.in.bits.data := zigzagModuleY.io.zigzagOut.bits

    val latch_deltaY = RegInit(0.S(16.W))
    
    when(deltaY.io.out.valid) {  
        latch_deltaY := deltaY.io.out.bits(0)
    }

    // --- Buffer Stage ---
    val buffer_rleY   = Reg(Vec(p.maxOutRLE, SInt(16.W)))
    val buffer_deltaY = Reg(SInt(16.W))
    val huffman_start_pulseY = RegInit(false.B)

    when(rleY.io.out.valid) {
        buffer_rleY   := rleY.io.out.bits
        buffer_deltaY := latch_deltaY  
        huffman_start_pulseY := true.B
    }.otherwise {
        huffman_start_pulseY := false.B
    }

    huffmanY.io.valid       := huffman_start_pulseY
    huffmanY.io.isLuminance := true.B
    huffmanY.io.dcDiff      := buffer_deltaY  
    huffmanY.io.acRLE       := buffer_rleY   

    io.bitstreamY := huffmanY.io.out
    io.doneY := huffmanY.io.done
    io.dctOutY := dctModuleY.io.dctOut.bits
    io.quantOutY := quantModuleY.io.out.bits
    io.zigzagOutY := zigzagModuleY.io.zigzagOut.bits
    io.encodedRLEY := rleY.io.out.bits
    io.encodedDeltaY := deltaY.io.out.bits

    // === Cb Channel ===
    val pCb = p.copy(qtChoice = 2)
    val dctModuleCb = Module(new DCTChisel)
    val quantModuleCb = Module(new QuantizationChisel(pCb))
    val zigzagModuleCb = Module(new ZigZagChisel(p))
    val huffmanCb = Module(new HuffmanStreamEncoder(p))

    dctModuleCb.io.in.valid := io.in.valid
    dctModuleCb.io.in.bits.matrixIn := io.in.bits.cbComponent
    quantModuleCb.io.in.valid := dctModuleCb.io.dctOut.valid
    quantModuleCb.io.in.bits.data := dctModuleCb.io.dctOut.bits
    quantModuleCb.io.quantTable := VecInit(pCb.getQuantTable.map(row => VecInit(row.map(_.S(12.W)))))
    zigzagModuleCb.io.in.valid := quantModuleCb.io.out.valid
    zigzagModuleCb.io.in.bits.matrixIn := quantModuleCb.io.out.bits

    val rleCb = Module(new RLEChiselEncode(p))
    val deltaCb = Module(new DeltaChiselEncode(p))
    
    val zigzagCb_valid_prev = RegNext(zigzagModuleCb.io.zigzagOut.valid, false.B)
    val zigzagCb_valid_edge = zigzagModuleCb.io.zigzagOut.valid && !zigzagCb_valid_prev
    
    rleCb.io.in.valid := zigzagCb_valid_edge
    rleCb.io.in.bits.data := zigzagModuleCb.io.zigzagOut.bits
    deltaCb.io.in.valid := zigzagCb_valid_edge
    deltaCb.io.in.bits.data := zigzagModuleCb.io.zigzagOut.bits

    val r_deltaCb = RegInit(0.S(16.W))
    val r_rleCb = Reg(Vec(p.maxOutRLE, SInt(16.W)))
    val r_huffmanCb_valid = RegInit(false.B)

    val buffer_rleCb   = Reg(Vec(p.maxOutRLE, SInt(16.W)))
    val buffer_deltaCb = Reg(SInt(16.W))
    val huffman_start_pulseCb = RegInit(false.B)

    when(rleCb.io.out.valid) {
        buffer_rleCb   := rleCb.io.out.bits
        buffer_deltaCb := deltaCb.io.out.bits(0)
        huffman_start_pulseCb := true.B
    }.otherwise {
        huffman_start_pulseCb := false.B
    }

    huffmanCb.io.valid       := huffman_start_pulseCb
    huffmanCb.io.isLuminance := false.B
    huffmanCb.io.dcDiff      := buffer_deltaCb
    huffmanCb.io.acRLE       := buffer_rleCb

    io.bitstreamCb := huffmanCb.io.out
    io.doneCb := huffmanCb.io.done
    io.dctOutCb := dctModuleCb.io.dctOut.bits
    io.quantOutCb := quantModuleCb.io.out.bits
    io.zigzagOutCb := zigzagModuleCb.io.zigzagOut.bits
    io.encodedRLECb := rleCb.io.out.bits
    io.encodedDeltaCb := deltaCb.io.out.bits

    // === Cr Channel ===
    val pCr = p.copy(qtChoice = 2)
    val dctModuleCr = Module(new DCTChisel)
    val quantModuleCr = Module(new QuantizationChisel(pCr))
    val zigzagModuleCr = Module(new ZigZagChisel(p))
    val huffmanCr = Module(new HuffmanStreamEncoder(p))

    dctModuleCr.io.in.valid := io.in.valid
    dctModuleCr.io.in.bits.matrixIn := io.in.bits.crComponent
    quantModuleCr.io.in.valid := dctModuleCr.io.dctOut.valid
    quantModuleCr.io.in.bits.data := dctModuleCr.io.dctOut.bits
    quantModuleCr.io.quantTable := VecInit(pCr.getQuantTable.map(row => VecInit(row.map(_.S(12.W)))))
    zigzagModuleCr.io.in.valid := quantModuleCr.io.out.valid
    zigzagModuleCr.io.in.bits.matrixIn := quantModuleCr.io.out.bits

    val rleCr = Module(new RLEChiselEncode(p))
    val deltaCr = Module(new DeltaChiselEncode(p))
    
    val zigzagCr_valid_prev = RegNext(zigzagModuleCr.io.zigzagOut.valid, false.B)
    val zigzagCr_valid_edge = zigzagModuleCr.io.zigzagOut.valid && !zigzagCr_valid_prev
    
    rleCr.io.in.valid := zigzagCr_valid_edge
    rleCr.io.in.bits.data := zigzagModuleCr.io.zigzagOut.bits
    deltaCr.io.in.valid := zigzagCr_valid_edge
    deltaCr.io.in.bits.data := zigzagModuleCr.io.zigzagOut.bits

    val buffer_rleCr   = Reg(Vec(p.maxOutRLE, SInt(16.W)))
    val buffer_deltaCr = Reg(SInt(16.W))
    val huffman_start_pulseCr = RegInit(false.B)

    when(rleCr.io.out.valid) {
        buffer_rleCr   := rleCr.io.out.bits
        buffer_deltaCr := deltaCr.io.out.bits(0)
        huffman_start_pulseCr := true.B
    }.otherwise {
        huffman_start_pulseCr := false.B
    }

    huffmanCr.io.valid       := huffman_start_pulseCr
    huffmanCr.io.isLuminance := false.B
    huffmanCr.io.dcDiff      := buffer_deltaCr
    huffmanCr.io.acRLE       := buffer_rleCr

    io.bitstreamCr := huffmanCr.io.out
    io.doneCr := huffmanCr.io.done
    io.dctOutCr := dctModuleCr.io.dctOut.bits
    io.quantOutCr := quantModuleCr.io.out.bits
    io.zigzagOutCr := zigzagModuleCr.io.zigzagOut.bits
    io.encodedRLECr := rleCr.io.out.bits
    io.encodedDeltaCr := deltaCr.io.out.bits
}

object GenerateVerilog extends App {
    val params = JPEGParams(8, 8, 1, true)
    (new ChiselStage).execute(
        args, 
        Seq(
            ChiselGeneratorAnnotation(() => new JPEGEncodeChisel(params)),
            TargetDirAnnotation("verilog_output") 
        )
    )
}