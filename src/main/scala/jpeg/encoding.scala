package jpeg

import chisel3._
import chisel3.util._

object RLEChiselEncode {
    def apply(params: JPEGParams, data: Valid[Vec[SInt]], out: Valid[Vec[SInt]], length: Valid[UInt]) = {
        val mod = Module(new RLEChiselEncode(params))
        mod.io.in := data
        mod.io.out := out
        mod.io.length := length
        mod
    }
}

object DeltaChiselEncode {
    def apply(params: JPEGParams, data: Valid[Vec[SInt]], out: Valid[Vec[SInt]]) = {
        val mod = Module(new DeltaChiselEncode(params))
        mod.io.in := data
        mod.io.out := out
        mod
    }
}

object EncodingState extends ChiselEnum {
    val idle, encode = Value
}

/** * Performs Run Length Encoding (JPEG Special Version: Zero-Run-Length)
  * Logic: Skips DC (index 0), counts consecutive Zeros for AC (index 1~63).
  */
class RLEChiselEncode(p: JPEGParams) extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(new Bundle{
            val data = Vec(p.totalElements, SInt(32.W)) 
        }))
        val out = Valid(Vec(p.maxOutRLE, SInt(16.W)))
        val length = Valid(UInt(8.W))
        val state = Output(EncodingState())
    })
    
    val stateReg = RegInit(EncodingState.idle)
    val dataReg = RegInit(VecInit(Seq.fill(p.totalElements)(0.S(32.W))))
    
    // Start from Index 1 (Skip DC)
    val dataIndex = RegInit(1.U(log2Ceil(p.totalElements+1).W))

    val outValid = RegInit(false.B)
    val lenValid = RegInit(false.B)
    val outputReg = RegInit(VecInit(Seq.fill(p.maxOutRLE)(0.S(16.W)))) 
    
    val consecutiveCounter = RegInit(0.U(log2Ceil(p.maxOutRLE+1).W))
    val valueCounter = RegInit(1.U(log2Ceil(p.maxOutRLE+1).W))
    
    // Initial Run Length = 0
    val consecutive = RegInit(0.S(16.W)) 

    val lenCounter = RegInit(0.U(log2Ceil(p.maxOutRLE+1).W))

    io.out.valid := outValid
    io.out.bits := outputReg
    io.length.valid := lenValid
    io.length.bits := lenCounter
    io.state := stateReg

    switch(stateReg){
        is(EncodingState.idle){
            outValid := false.B
            lenValid := false.B
            
            when(io.in.valid){ 
                dataReg := io.in.bits.data
                stateReg := EncodingState.encode
                
                dataIndex := 1.U 
                consecutive := 0.S 
                
                consecutiveCounter := 0.U
                valueCounter := 1.U
                lenCounter := 0.U
            }
        }

        is(EncodingState.encode){
            when (dataIndex < p.totalElements.U) {
                val currentVal = dataReg(dataIndex)
                
                when(currentVal === 0.S) {
                    consecutive := consecutive + 1.S
                } 
                .otherwise {
                    outputReg(consecutiveCounter) := consecutive
                    outputReg(valueCounter) := currentVal.asSInt
                    
                    consecutiveCounter := consecutiveCounter + 2.U
                    valueCounter := valueCounter + 2.U
                    lenCounter := lenCounter + 2.U
                    
                    consecutive := 0.S
                }
                dataIndex := dataIndex + 1.U
            }
            .otherwise {
                // EOB
                outputReg(consecutiveCounter) := 0.S
                outputReg(valueCounter) := 0.S
                
                outValid := true.B
                lenValid := true.B
                stateReg := EncodingState.idle
            }
        }
    }
}

/** Performs Delta Encoding (DPCM)
  * Logic: Only calculates difference for DC (index 0). One cycle latency.
  */
class DeltaChiselEncode(p: JPEGParams) extends Module {
    val io = IO(new Bundle {
        val in = Flipped(Valid(new Bundle{
            val data = Vec(p.totalElements, SInt(32.W))
        }))
        val out = Valid(Vec(p.totalElements, SInt(16.W))) 
        val state = Output(EncodingState())
    })
    
    val stateReg = RegInit(EncodingState.idle)
    val outValid = RegInit(false.B)
    val outputReg = RegInit(VecInit(Seq.fill(p.totalElements)(0.S(16.W)))) 
    
    // 用來儲存上一個 Block 的 DC 值
    val prevDC = RegInit(0.S(32.W))

    io.state := stateReg
    io.out.valid := outValid
    io.out.bits := outputReg

    switch(stateReg){
        is(EncodingState.idle){
            outValid := false.B
            
            when(io.in.valid){ // 這裡直接用 valid，不要用 fire
                // 1. 馬上計算差值
                val currentDC = io.in.bits.data(0)
                val diff = currentDC - prevDC
                
                // 2. 更新輸出
                outputReg(0) := diff.asSInt
                
                // 3. 清空其他位置 (確保乾淨)
                for(i <- 1 until p.totalElements) {
                    outputReg(i) := 0.S
                }
                
                // 4. 更新 prevDC 給下一次用
                prevDC := currentDC
                
                // 直接進入完成狀態
                stateReg := EncodingState.encode
            }
        }

        is(EncodingState.encode){
            // 一個 Cycle 後直接發出 Valid，不用跑迴圈
            outValid := true.B
            // printf(p"[Delta] Outputting DC Diff = ${outputReg(0)}\n")
            stateReg := EncodingState.idle
        }
    }
}