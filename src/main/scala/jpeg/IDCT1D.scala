package jpeg

import chisel3._
import chisel3.util._

/**
  * IDCT 1D Pipeline Module (8-Stage Optimized)
  * @param inputWidth 
  */
class IDCT1D(inputWidth: Int = 32) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Valid(new Bundle {
      val matrixIn = Input(Vec(8, Vec(8, SInt(inputWidth.W))))
    }))
    val idctOut = Valid(Vec(8, Vec(8, SInt(32.W))))
  })

  // --- AAN Constants ---
  // Scale bits = 12 (4096)
  val C4 = 2896.S(32.W) // 0.7071
  val C2 = 3784.S(32.W) // 0.9239
  val C6 = 1567.S(32.W) // 0.3827

  // --- Pipeline Registers (Expanded to 8 Stages) ---
  
  val stage1 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage2 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage3 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage4 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage4_rot_cross = Reg(Vec(8, Vec(2, SInt(32.W)))) 
  val stage5 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage6 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage7 = Reg(Vec(8, Vec(8, SInt(32.W))))
  val stage8 = Reg(Vec(8, Vec(8, SInt(32.W))))

  // --- Valid Signal Pipeline (8 Stages) ---
  val valid_s1 = RegNext(io.in.valid, false.B)
  val valid_s2 = RegNext(valid_s1, false.B)
  val valid_s3 = RegNext(valid_s2, false.B)
  val valid_s4 = RegNext(valid_s3, false.B)
  val valid_s5 = RegNext(valid_s4, false.B)
  val valid_s6 = RegNext(valid_s5, false.B)
  val valid_s7 = RegNext(valid_s6, false.B)
  val valid_s8 = RegNext(valid_s7, false.B)

  io.idctOut.valid := valid_s8
  io.idctOut.bits  := stage8

  // ---------------------------------------------------------
  // [Stage 1] Load / Reorder
  // ---------------------------------------------------------
  for (row <- 0 until 8) {
    val in = io.in.bits.matrixIn(row)
    stage1(row)(0) := in(0)
    stage1(row)(1) := in(4)
    stage1(row)(2) := in(2)
    stage1(row)(3) := in(6)
    stage1(row)(4) := in(1)
    stage1(row)(5) := in(5)
    stage1(row)(6) := in(3) 
    stage1(row)(7) := in(7)
  }

  // ---------------------------------------------------------
  // [Stage 2] Pre-calculation 
  // ---------------------------------------------------------
  for (row <- 0 until 8) {
    val s0 = stage1(row) 
    stage2(row)(0) := s0(0)
    stage2(row)(1) := s0(1)
    stage2(row)(2) := s0(2)
    stage2(row)(3) := s0(3)
    stage2(row)(4) := s0(4) +& s0(7)
    stage2(row)(5) := s0(5) -& s0(6)
    stage2(row)(6) := s0(5) +& s0(6)
    stage2(row)(7) := s0(4) -& s0(7)
  }

  // ---------------------------------------------------------
  // [Stage 3] Butterfly 1 
  // ---------------------------------------------------------
  for (row <- 0 until 8) {
    val s1 = stage2(row)
    stage3(row)(0) := s1(0) +& s1(1)
    stage3(row)(1) := s1(0) -& s1(1)
    stage3(row)(2) := s1(2) -& s1(3)
    stage3(row)(3) := s1(2) +& s1(3)
    stage3(row)(4) := -s1(4) +& s1(5)
    stage3(row)(5) := s1(4) +& s1(5)
    stage3(row)(6) := s1(6)
    stage3(row)(7) := s1(7)
  }

  // ---------------------------------------------------------
  // [Stage 4] Rotation Multiply 
  // ---------------------------------------------------------
  for (row <- 0 until 8) {
    val s2 = stage3(row)
    stage4(row)(0) := s2(0)
    stage4(row)(1) := s2(1)
    stage4(row)(2) := s2(2)
    stage4(row)(5) := s2(5)
    
    stage4(row)(3) := ((s2(3) * C4) +& 2048.S >> 12).asSInt
    stage4(row)(4) := ((s2(4) * C4) +& 2048.S >> 12).asSInt
    
    stage4(row)(6) := ((s2(6) * C6) +& 2048.S >> 12).asSInt
    stage4(row)(7) := ((s2(7) * C2) +& 2048.S >> 12).asSInt
    
    stage4_rot_cross(row)(0) := ((s2(6) * C2) +& 2048.S >> 12).asSInt
    stage4_rot_cross(row)(1) := ((s2(7) * C6) +& 2048.S >> 12).asSInt
  }

  // ---------------------------------------------------------
  // [Stage 5] Rotation Add 
  // ---------------------------------------------------------
  for (row <- 0 until 8) {
    val s3 = stage4(row)
    val s3_cross = stage4_rot_cross(row)

    // Pass-through
    stage5(row)(0) := s3(0)
    stage5(row)(1) := s3(1)
    stage5(row)(2) := s3(2)
    stage5(row)(3) := s3(3)
    stage5(row)(4) := s3(4)
    stage5(row)(5) := s3(5)

    stage5(row)(6) := -s3(6) +& s3(7)
    stage5(row)(7) := s3_cross(0) +& s3_cross(1)
  }

  // ---------------------------------------------------------
  // [Stage 6] Butterfly 2
  // ---------------------------------------------------------
  for (row <- 0 until 8) {
    val s4 = stage5(row)
    
    stage6(row)(0) := s4(0)
    stage6(row)(1) := s4(1)
    stage6(row)(2) := s4(2) -& s4(3)
    stage6(row)(3) := s4(3)
    stage6(row)(4) := s4(4)
    stage6(row)(5) := s4(5) -& s4(7)
    stage6(row)(6) := s4(6)
    stage6(row)(7) := -s4(4) +& s4(7) //
  }

  // ---------------------------------------------------------
  // [Stage 7] Butterfly 3 
  // ---------------------------------------------------------
  for (row <- 0 until 8) {
    val s5 = stage6(row)
    
    stage7(row)(0) := s5(0) +& s5(3)
    stage7(row)(1) := s5(1) +& s5(2)
    stage7(row)(2) := s5(1) -& s5(2)
    stage7(row)(3) := s5(0) -& s5(3)
    stage7(row)(4) := s5(4) +& s5(6)
    stage7(row)(5) := s5(5)
    stage7(row)(6) := s5(6)
    stage7(row)(7) := s5(7)
  }

  // ---------------------------------------------------------
  // [Stage 8] Output 
  // ---------------------------------------------------------
  for (row <- 0 until 8) {
    val s6 = stage7(row)
    
    stage8(row)(0) := s6(0) +& s6(7)
    stage8(row)(7) := s6(0) -& s6(7)
    stage8(row)(1) := s6(1) +& s6(6)
    stage8(row)(6) := s6(1) -& s6(6)
    stage8(row)(2) := s6(2) +& s6(5)
    stage8(row)(5) := s6(2) -& s6(5)
    stage8(row)(3) := s6(3) +& s6(4)
    stage8(row)(4) := s6(3) -& s6(4)
  }
}
