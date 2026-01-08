package jpeg

import chisel3._
import chisel3.util._

/**
  * IDCT 1D Pipeline Module (Matrix Multiplication Version)
  * 使用直接矩陣乘法定義，保證數學正確性，消除 Butterfly 結構錯誤。
  */
class IDCT1D(inputWidth: Int = 32) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Valid(new Bundle {
      val matrixIn = Input(Vec(8, Vec(8, SInt(inputWidth.W))))
    }))
    val idctOut = Valid(Vec(8, Vec(8, SInt(32.W))))
  })

  // IDCT 係數表 (Scaled by 4096)
  // 這是標準 Type-II IDCT 係數矩陣
  val coeffs = VecInit(Seq(
    VecInit(Seq(4096.S, 4017.S, 3784.S, 3406.S, 2896.S, 2276.S, 1567.S, 799.S)),
    VecInit(Seq(4096.S, 3406.S, 1567.S, -799.S, -2896.S, -4017.S, -3784.S, -2276.S)),
    VecInit(Seq(4096.S, 2276.S, -1567.S, -4017.S, -2896.S, 799.S, 3784.S, 3406.S)),
    VecInit(Seq(4096.S, 799.S, -3784.S, -2276.S, 2896.S, 3406.S, -1567.S, -4017.S)),
    VecInit(Seq(4096.S, -799.S, -3784.S, 2276.S, 2896.S, -3406.S, -1567.S, 4017.S)),
    VecInit(Seq(4096.S, -2276.S, -1567.S, 4017.S, -2896.S, -799.S, 3784.S, -3406.S)),
    VecInit(Seq(4096.S, -3406.S, 1567.S, 799.S, -2896.S, 4017.S, -3784.S, 2276.S)),
    VecInit(Seq(4096.S, -4017.S, 3784.S, -3406.S, 2896.S, -2276.S, 1567.S, -799.S))
  ))

  // Pipeline Registers (保持 8 級延遲以匹配你的設計)
  val stage1_in = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage2_mul = Reg(Vec(8, Vec(8, Vec(8, SInt(32.W))))) 
  val stage3_sum1 = Reg(Vec(8, Vec(8, Vec(4, SInt(32.W)))))
  val stage4_sum2 = Reg(Vec(8, Vec(8, Vec(2, SInt(32.W)))))
  val stage5_out = Reg(Vec(8, Vec(8, SInt(32.W))))
  
  val stage6 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage7 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage8 = Reg(Vec(8, Vec(8, SInt(32.W))))

  // Valid Pipeline
  val v1 = RegNext(io.in.valid, false.B)
  val v2 = RegNext(v1, false.B)
  val v3 = RegNext(v2, false.B)
  val v4 = RegNext(v3, false.B)
  val v5 = RegNext(v4, false.B)
  val v6 = RegNext(v5, false.B)
  val v7 = RegNext(v6, false.B)
  val v8 = RegNext(v7, false.B)

  io.idctOut.valid := v8
  io.idctOut.bits := stage8

  def mul(a: SInt, c: SInt): SInt = ((a * c) +& 2048.S >> 12).asSInt

  // Stage 1: Load
  for(r <- 0 until 8; c <- 0 until 8) {
    stage1_in(r)(c) := io.in.bits.matrixIn(r)(c)
  }

  // Stage 2: Multiply (out[n] = sum(in[k] * coeff[n][k]))
  // 注意：這是 1D IDCT，對每一行做變換
  for(r <- 0 until 8) {       // Row
    for(n <- 0 until 8) {     // Output Index
      for(k <- 0 until 8) {   // Input Index (Frequency)
        stage2_mul(r)(n)(k) := mul(stage1_in(r)(k), coeffs(n)(k))
      }
    }
  }

  // Stage 3: Adder Tree L1 (8 -> 4)
  for(r <- 0 until 8; n <- 0 until 8) {
    stage3_sum1(r)(n)(0) := stage2_mul(r)(n)(0) +& stage2_mul(r)(n)(1)
    stage3_sum1(r)(n)(1) := stage2_mul(r)(n)(2) +& stage2_mul(r)(n)(3)
    stage3_sum1(r)(n)(2) := stage2_mul(r)(n)(4) +& stage2_mul(r)(n)(5)
    stage3_sum1(r)(n)(3) := stage2_mul(r)(n)(6) +& stage2_mul(r)(n)(7)
  }

  // Stage 4: Adder Tree L2 (4 -> 2)
  for(r <- 0 until 8; n <- 0 until 8) {
    stage4_sum2(r)(n)(0) := stage3_sum1(r)(n)(0) +& stage3_sum1(r)(n)(1)
    stage4_sum2(r)(n)(1) := stage3_sum1(r)(n)(2) +& stage3_sum1(r)(n)(3)
  }

  // Stage 5: Adder Tree L3 (2 -> 1)
  for(r <- 0 until 8; n <- 0 until 8) {
    stage5_out(r)(n) := stage4_sum2(r)(n)(0) +& stage4_sum2(r)(n)(1)
  }

  // Stage 6-8: Pass
  stage6 := stage5_out
  stage7 := stage6
  stage8 := stage7
}