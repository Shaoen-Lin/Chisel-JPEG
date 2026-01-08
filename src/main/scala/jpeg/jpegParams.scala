package jpeg

import chisel3._
import chisel3.util._

/**
  * JPEG Parameters for Chisel Modules
  */
case class JPEGParams(
    givenRows: Int = 8, 
    givenCols: Int = 8, 
    qtChoice: Int = 0, 
    encodingChoice: Boolean = true
) {
    val numRows = 8
    val numCols = 8
    val totalElements = numRows * numCols
    val givenTotalElements = givenRows * givenCols
    
    // 定義 RLE 最大緩衝區大小
    val maxOutRLE = totalElements * 2

    // [修正] 移除 ": Width" 顯式型別宣告，讓編譯器自動推斷
    val w16 = 16.W
    val w8 = 8.W

    def getQuantTable: Seq[Seq[Int]] = qtChoice match {
        case 0 => QuantizationTables.qEmpty
        case 1 => QuantizationTables.qt1
        case 2 => QuantizationTables.qt2
        case _ => throw new IllegalArgumentException("Invalid qtChoice, input 0, 1, or 2")
    }

    // Decoder 專用 (Luminance)
    def getQuantTableLuminance: Seq[Seq[Int]] = QuantizationTables.qt1

    // Decoder 專用 (Chrominance)
    def getQuantTableChroma: Seq[Seq[Int]] = QuantizationTables.qt2
}

object QuantizationTables {
    val qEmpty = Seq.fill(8)(Seq.fill(8)(0))

    // val qt1 = Seq(
    //     Seq(16, 11, 10, 16, 24, 40, 51, 61),
    //     Seq(12, 12, 14, 19, 26, 58, 60, 55),
    //     Seq(14, 13, 16, 24, 40, 57, 69, 56),
    //     Seq(14, 17, 22, 29, 51, 87, 80, 62),
    //     Seq(18, 22, 37, 56, 68, 109, 103, 77),
    //     Seq(24, 35, 55, 64, 81, 104, 113, 92),
    //     Seq(49, 64, 78, 87, 103, 121, 120, 101),
    //     Seq(72, 92, 95, 98, 112, 100, 103, 99)
    // )

    // val qt2 = Seq(
    //     Seq(17, 18, 24, 47, 99, 99, 99, 99),
    //     Seq(18, 21, 26, 66, 99, 99, 99, 99),
    //     Seq(24, 26, 56, 99, 99, 99, 99, 99),
    //     Seq(47, 66, 99, 99, 99, 99, 99, 99),
    //     Seq(99, 99, 99, 99, 99, 99, 99, 99),
    //     Seq(99, 99, 99, 99, 99, 99, 99, 99),
    //     Seq(99, 99, 99, 99, 99, 99, 99, 99),
    //     Seq(99, 99, 99, 99, 99, 99, 99, 99)
    // )

    // JPEG Standard Luminance Table (Quality ~90)
    // 數值大幅減小，特別是右下角的高頻區域，從 100+ 降到了 20 左右
    val qt1 = Seq(
        Seq( 3,  2,  2,  3,  5,  8, 10, 12),
        Seq( 2,  2,  3,  4,  5, 12, 12, 11),
        Seq( 3,  3,  3,  5,  8, 11, 14, 11),
        Seq( 3,  3,  4,  6, 10, 17, 16, 12),
        Seq( 4,  4,  7, 11, 14, 22, 21, 15),
        Seq( 5,  7, 11, 13, 16, 21, 23, 18),
        Seq(10, 13, 16, 17, 21, 24, 24, 20),
        Seq(14, 18, 19, 20, 22, 20, 21, 20)
    )

    // JPEG Standard Chrominance Table (Quality ~90)
    // 色度表也同步調整，原本滿滿的 99 都降為 20
    val qt2 = Seq(
        Seq( 3,  4,  5,  9, 20, 20, 20, 20),
        Seq( 4,  4,  5, 13, 20, 20, 20, 20),
        Seq( 5,  5, 11, 20, 20, 20, 20, 20),
        Seq( 9, 13, 20, 20, 20, 20, 20, 20),
        Seq(20, 20, 20, 20, 20, 20, 20, 20),
        Seq(20, 20, 20, 20, 20, 20, 20, 20),
        Seq(20, 20, 20, 20, 20, 20, 20, 20),
        Seq(20, 20, 20, 20, 20, 20, 20, 20)
    )
}