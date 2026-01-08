package jpeg

import chisel3._
import chisel3.util._

object ZigZagState extends ChiselEnum {
    val idle, processing = Value
}

object ZigZagChisel {
    def apply(params: JPEGParams, matrixIn: Valid[Vec[Vec[SInt]]], zigzagOut: Valid[Vec[Vec[SInt]]]) = {
        val mod = Module(new ZigZagChisel(params))
        mod.io.in := matrixIn
        mod.io.zigzagOut := zigzagOut
        mod
    }
}

// === Encoder ZigZag (保持 32.W 以配合 Quantization 輸出) ===
class ZigZagChisel(p: JPEGParams) extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(new Bundle {
            val matrixIn = Vec(p.numRows, Vec(p.numCols, SInt(32.W)))
        }))
        val zigzagOut = Valid(Vec(p.totalElements, SInt(32.W)))
        val state = Output(ZigZagState())
    })

    val inMatrix = RegInit(VecInit(Seq.fill(p.numRows)(VecInit(Seq.fill(p.numCols)(0.S(32.W))))))
    val outReg = RegInit(VecInit(Seq.fill(p.totalElements)(0.S(32.W))))
    
    val count = RegInit(0.U(6.W))
    val row   = RegInit(0.U(3.W)) 
    val col   = RegInit(0.U(3.W))
    val isUp  = RegInit(true.B)
    
    // [修正] validOut 預設為 false，避免 latch 住
    val validOut  = RegInit(false.B)
    validOut := false.B 

    val stateReg = RegInit(ZigZagState.idle)
    io.state := stateReg

    switch(stateReg) {
        is(ZigZagState.idle) {
            when (io.in.valid) {
                stateReg := ZigZagState.processing
                inMatrix := io.in.bits.matrixIn
                count := 0.U
                row := 0.U
                col := 0.U
                isUp := true.B
            }
        } 
        
        is(ZigZagState.processing) {
            when(count < p.totalElements.U) {
                outReg(count) := inMatrix(row)(col)
                
                when(isUp) {
                    when(col === 7.U) {
                        row := row + 1.U
                        isUp := false.B
                    }.elsewhen(row === 0.U) {
                        col := col + 1.U
                        isUp := false.B
                    }.otherwise {
                        row := row - 1.U
                        col := col + 1.U
                    }
                }.otherwise {
                    when(row === 7.U) {
                        col := col + 1.U
                        isUp := true.B
                    }.elsewhen(col === 0.U) {
                        row := row + 1.U
                        isUp := true.B
                    }.otherwise {
                        row := row + 1.U
                        col := col - 1.U
                    }
                }
                
                count := count + 1.U
                when(count === (p.totalElements.U - 1.U)) {
                    validOut := true.B // 這裡拉高，會在下一個 cycle 輸出 valid
                    stateReg := ZigZagState.idle
                }
            }
        }
    }

    io.zigzagOut.bits := outReg
    io.zigzagOut.valid := validOut
}

class InverseZigZagChisel(p: JPEGParams) extends Module {
    val io = IO(new Bundle {
        // [回復] 輸入改回並列 (一次吃 64 個)，變數名稱改回 zigzagIn
        val in = Flipped(Valid(new Bundle {
            val zigzagIn = Vec(p.totalElements, SInt(16.W))
        }))
        val matrixOut = Valid(Vec(p.numRows, Vec(p.numCols, SInt(16.W)))) 
    })

    // 靜態 Zigzag 查表 (Index 0~63 -> (Row, Col))
    // 這會生成純組合電路的連線，或者單純的 Register mapping
    val zigzagMap = Array(
        (0,0), (0,1), (1,0), (2,0), (1,1), (0,2), (0,3), (1,2),
        (2,1), (3,0), (4,0), (3,1), (2,2), (1,3), (0,4), (0,5),
        (1,4), (2,3), (3,2), (4,1), (5,0), (6,0), (5,1), (4,2),
        (3,3), (2,4), (1,5), (0,6), (0,7), (1,6), (2,5), (3,4),
        (4,3), (5,2), (6,1), (7,0), (7,1), (6,2), (5,3), (4,4),
        (3,5), (2,6), (1,7), (2,7), (3,6), (4,5), (5,4), (6,3),
        (7,2), (7,3), (6,4), (5,5), (4,6), (3,7), (4,7), (5,6),
        (6,5), (7,4), (7,5), (6,6), (5,7), (6,7), (7,6), (7,7)
    )

    // 使用 RegNext 讓訊號穩定過一個 Cycle (Pipeline Stage)
    val validReg = RegNext(io.in.valid, false.B)
    val dataReg  = RegNext(io.in.bits.zigzagIn)

    io.matrixOut.valid := validReg

    // 初始化輸出矩陣
    for (r <- 0 until 8) {
        for (c <- 0 until 8) {
            io.matrixOut.bits(r)(c) := 0.S
        }
    }

    // 核心邏輯：直接把 Input Vector 根據查表填入 Output Matrix
    for (i <- 0 until 64) {
        val (r, c) = zigzagMap(i)
        // 這裡做簡單的 Wiring：把第 i 個輸入連到矩陣的 (r, c)
        if (i < p.totalElements) {
             io.matrixOut.bits(r)(c) := dataReg(i)
        }
    }
}