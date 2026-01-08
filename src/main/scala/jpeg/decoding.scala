package jpeg

import chisel3._
import chisel3.util._

object RLEDecodingState extends ChiselEnum {
    val idle, process, done = Value
}

class RLEChiselDecode(p: JPEGParams) extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(new Bundle {
            val data = Vec(p.maxOutRLE, SInt(16.W))
            val length = UInt(8.W)
        }))
        val out = Valid(Vec(p.totalElements, SInt(16.W)))
        val state = Output(RLEDecodingState())
    })

    val stateReg = RegInit(RLEDecodingState.idle)
    
    // --- 修正 1: 加入輸入資料的暫存器 (Latch) ---
    val dataReg = Reg(Vec(p.maxOutRLE, SInt(16.W)))
    val lengthReg = RegInit(0.U(8.W))
    // ------------------------------------------

    val outputReg = RegInit(VecInit(Seq.fill(p.totalElements)(0.S(16.W))))
    val inIdx = RegInit(0.U(8.W))
    val outIdx = RegInit(1.U(8.W))

    io.state := stateReg
    io.out.valid := (stateReg === RLEDecodingState.done)
    io.out.bits := outputReg

    switch(stateReg) {
        is(RLEDecodingState.idle) {
            when(io.in.valid) {
                // --- 修正 2: 在 Valid 當下把資料存起來 ---
                dataReg := io.in.bits.data
                lengthReg := io.in.bits.length
                
                stateReg := RLEDecodingState.process
                inIdx := 0.U
                outIdx := 1.U
                
                for(i <- 0 until p.totalElements) {
                    outputReg(i) := 0.S
                }
                
                // 這裡要檢查傳進來的 length (注意：如果 length 是 0，直接 done)
                when(io.in.bits.length === 0.U) {
                    stateReg := RLEDecodingState.done
                }
            }
        }

        is(RLEDecodingState.process) {
            // --- 修正 3: 使用內部的 Reg 進行運算，而不是 io.in ---
            when(inIdx < lengthReg) {
                val run = dataReg(inIdx)
                val value = dataReg(inIdx + 1.U)
                
                val targetIdx = outIdx + run.asUInt
                outputReg(targetIdx) := value
                
                outIdx := targetIdx + 1.U
                inIdx := inIdx + 2.U
            } .otherwise {
                stateReg := RLEDecodingState.done
            }
        }

        is(RLEDecodingState.done) {
            stateReg := RLEDecodingState.idle
        }
    }
}

class DeltaChiselDecode(p: JPEGParams) extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(new Bundle {
            val data = Vec(p.totalElements, SInt(16.W))
        }))
        val out = Valid(Vec(p.totalElements, SInt(16.W)))
    })

    val prevDC = RegInit(0.S(16.W))
    val outValid = RegNext(io.in.valid)
    val outData = RegInit(VecInit(Seq.fill(p.totalElements)(0.S(16.W))))

    io.out.valid := outValid
    io.out.bits := outData

    when(io.in.valid) {
        val diff = io.in.bits.data(0)
        val restoredDC = diff + prevDC
        
        outData(0) := restoredDC
        prevDC := restoredDC

        for (i <- 1 until p.totalElements) {
            outData(i) := io.in.bits.data(i)
        }
    }
}