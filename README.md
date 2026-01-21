# Chisel JPEG 

This project implements a complete JPEG hardware encoder and decoder for raw pixel data, designed as a Computer Architecture final project. The implementation includes comprehensive verification and achieves high-fidelity image reconstruction.

More information can be found here: https://hackmd.io/@sysprog/SkXaZFvbZx

## Overview

JPEG compression reduces file size by creating patterns in color values through a series of transformations. This hardware implementation provides both encoding and decoding pipelines with extensive optimization and verification.

### Compression Pipeline

The encoding process follows the standard JPEG workflow:

1. **Discrete Cosine Transform (DCT)** - Transforms spatial domain to frequency domain
2. **Quantization** - Reduces precision of DCT coefficients
3. **Zigzag Scanning** - Reorders coefficients for better compression
4. **Entropy Coding** - Applies RLE/DPCM followed by Huffman encoding

### Decompression Pipeline

The decoding process reverses the encoding steps:

1. **Entropy Decoding** - Huffman decoding followed by Inverse RLE/DPCM to recover quantized coefficients
2. **Inverse Zigzag** - Restores 2D block structure
3. **Dequantization** - Scales coefficients back
4. **Inverse DCT (IDCT)** - Reconstructs spatial domain pixels

![JPEG Compression Overview](https://github.com/Darren-lin/Chisel-JPEG/blob/main/resources/JPEGCompressionOverview.png)

## Key Features & Optimizations

### DCT/IDCT 
- Implemented **AAN (Arai-Agui-Nakajima) algorithm** reducing complexity from O(N⁴) to O(N²)
- Row-column decomposition with transpose buffer
- Optimized fixed-point arithmetic to prevent overflow

### Optimization
- **Quantization rounding**: Fixed signed round-to-nearest for negative values (e.g., -1.49 now correctly rounds to -1 instead of -2)

### Huffman Encoding/Decoding
- **Complete/Partial match disambiguation**: Added success signal to prevent premature symbol lock
- **Luminance/Chrominance separation**: Correctly handles 0x00 ambiguity (EOB vs valid value)
- **5-stage FSM** for encoder with flush mechanism to prevent data loss at block boundaries
- **Variable-length code handling** with search/read state machine for decoder

### RLE & DPCM Integration
- **Cross-block state retention**: Added prevDC register for correct delta calculations
- **Block-aware processing**: Modified state machine to skip index 0 for AC coefficients
- **Stream-based architecture**: Full compatibility with Ready/Valid interface

### Auxiliary Modules for Decoding
- **Marker Parser**: Filters metadata (APPn, DQT) and handles byte stuffing (0xFF00 → 0xFF)
- **Serializer**: Converts 16-bit words to 1-bit serial stream with robust flush mechanism
- **Huffman Bridge**: Buffers streaming decoder output into complete 8×8 blocks for IDCT

## Usage

### Running Tests

You can run the included tests with the following commands (make sure to comment out jpegEncoderTester.scala and jpegDecoderTester.scala first).
```bash
sbt test
```

### Round-Trip Verification

The project includes Python scripts for end-to-end verification:

- `calculate_comp_ratio.py`: Encapsulates raw payload into standard JPEG format with headers (SOI, DQT, DHT, SOS)
- `calculate_psnr.py`: Compares hardware decoded output with ground truth

**Workflow**: Raw → HW Encode → Bitstream → Python → .jpg → HW Decode → Reconstructed → PSNR

#### Step1. Encoder Verification

Test hardware encoding path (DCT → Huffman):
```bash
sbt "testOnly jpeg.JPEGEncodeChiselTest"
```
#### Step 2. JPEG File Encapsulation

Wrap the raw bitstream payload with standard JPEG headers and calculate compression ratio:
```bash
python3 calculate_comp_ratio.py
```

#### Step3. Decoder Verification

Test hardware decoding path (Huffman → IDCT):
```bash
sbt "testOnly jpeg.JPEGDecodeChiselTest"
```

#### Step 4. Quality Measurement

Compare reconstructed pixels with ground truth and calculate PSNR metrics:
```bash
python3 calculate_psnr.py
```

## Verification Results

### Quality Metrics (PSNR)
- **Y & Cb channels**: >34 dB (SUCCESS) - High fidelity reconstruction
- **Cr channel**: 28.38 dB (GOOD) - Acceptable tradeoff from fixed-point truncation

### Performance
- **DCT**: Optimized from 7min 21sec to pipeline-compliant latency
- **IDCT**: Reduced from 5min 57sec with AAN algorithm
- **End-to-end**: Complete round-trip verification passing

### Known Characteristics
- **Compression ratio**: Shows negative space saving (-236%) for small test data due to header overhead (~600 bytes) exceeding single 8×8 block payload (192 bytes). This is expected behavior, not a bug.

## Progress

- [x] JPEG Compression
    - [x] Model
    - [x] Model test
    - [x] Hardware Encoding
         - [x] Discrete Cosine Transform (DCT) with AAN optimization
         - [x] DCT Tests
         - [x] Quantization with signed rounding
         - [x] Quantization Tests
         - [x] Zigzag Parsing with parameterized bit-width
         - [x] Zigzag Tests
         - [x] Run Length Encoding (RLE) with block awareness
         - [x] RLE Tests
         - [x] Delta Encoding (DPCM) with state retention
         - [x] DPCM Tests
         - [x] Huffman Encoding with 5-stage FSM
         - [x] Huffman Encoder Tests
    - [x] Hardware Decoding
         - [x] Inverse Discrete Cosine Transform (IDCT) with AAN
         - [x] IDCT pre-scaling and rounding bias fixes
         - [x] Inverse DCT Tests
         - [x] Dequantization with signed rounding
         - [x] Dequantization Tests
         - [x] Zigzag Reverse
         - [x] Zigzag Reverse Tests
         - [x] Run Length Decoding (RLE)
         - [x] RLE Decoding Tests
         - [x] Delta Decoding (DPCM)
         - [x] DPCM Decoding Tests
         - [x] Huffman Decoding with VLC state machine
         - [x] Huffman Decoder Tests
    - [x] Integration & Verification
         - [x] Top-level encoder module
         - [x] Top-level decoder module
         - [x] Marker Parser
         - [x] Word-to-Bit Serializer
         - [x] Huffman Bridge
         - [x] End-to-End Test Harness
         - [x] Round-trip verification (Encode → Decode)
         - [x] PSNR calculation
         - [x] Compression ratio measurement

## Future Work

- [ ] **Advanced Entropy Coding**: Implement Arithmetic Coding for improved compression
- [ ] **Hardware Optimization**: Introduce Shift-Add or CORDIC for DCT area reduction
- [ ] **Precision Enhancement**: Further improve IDCT accuracy for Cr channel
- [ ] **Multi-cycle DCT**: Explore area-time tradeoffs
- [ ] **Extended Format Support**: Progressive JPEG, different chroma subsampling

## References
- A. Arai, T. Agui, and M. Nakajima: "A fast and concise parallel implementation of the 8×8 2D forward and inverse DCTs"
- G. K. Wallace: "The JPEG Still Picture Compression Standard"
- SixLabors ImageSharp Team: "Implementing or porting an accurate, SIMD optimized IDCT algorithm" - https://github.com/SixLabors/ImageSharp/issues/205
- European Patent EP1363198A2: "Method and device for discrete cosine transformation"
- "Scaled AAN for Fixed-Point Multiplier-Free IDCT"
- ISO/IEC 10918-1: JPEG Standard
- ISO/IEC 10918-5:2013: JPEG File Interchange Format (JFIF)