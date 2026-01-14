import struct
import os

INPUT_DIR = "."  
OUTPUT_FILE = "hw_output/final_encoded.jpg"

RAW_WIDTH = 8
RAW_HEIGHT = 8
RAW_CHANNELS = 3 # Y, Cb, Cr
RAW_SIZE = RAW_WIDTH * RAW_HEIGHT * RAW_CHANNELS # 192 bytes

def write_marker(f, marker):
    f.write(bytes([0xFF, marker]))

def write_dqt(f):
    # Luminance
    lum_qtable = [
        16, 11, 10, 16, 24, 40, 51, 61,
        12, 12, 14, 19, 26, 58, 60, 55,
        14, 13, 16, 24, 40, 57, 69, 56,
        14, 17, 22, 29, 51, 87, 80, 62,
        18, 22, 37, 56, 68, 109, 103, 77,
        24, 35, 55, 64, 81, 104, 113, 92,
        49, 64, 78, 87, 103, 121, 120, 101,
        72, 92, 95, 98, 112, 100, 103, 99
    ]
    # Chrominance
    chr_qtable = [
        17, 18, 24, 47, 99, 99, 99, 99,
        18, 21, 26, 66, 99, 99, 99, 99,
        24, 26, 56, 99, 99, 99, 99, 99,
        47, 66, 99, 99, 99, 99, 99, 99,
        99, 99, 99, 99, 99, 99, 99, 99,
        99, 99, 99, 99, 99, 99, 99, 99,
        99, 99, 99, 99, 99, 99, 99, 99,
        99, 99, 99, 99, 99, 99, 99, 99
    ]

    write_marker(f, 0xDB)
    # Length = 2 + 65 + 65 = 132
    f.write(struct.pack(">H", 132))
    f.write(bytes([0])) # Destination 0 (Lum)
    f.write(bytes(lum_qtable))
    f.write(bytes([1])) # Destination 1 (Chr)
    f.write(bytes(chr_qtable))

def write_sof0(f, width, height):
    write_marker(f, 0xC0)
    # Length = 8 + 3 * 3 = 17
    f.write(struct.pack(">H", 17))
    f.write(bytes([8])) # Precision
    f.write(struct.pack(">H", height))
    f.write(struct.pack(">H", width))
    f.write(bytes([1, 0x11, 0, 2, 0x11, 1, 3, 0x11, 1]))

def write_dht(f):
    # JPEG Huffman Tables
    # DC Luminance
    dc_lum_len = [0, 1, 5, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0]
    dc_lum_val = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11]
    
    # DC Chrominance
    dc_chr_len = [0, 3, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0]
    dc_chr_val = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11]
    
    # AC Luminance
    ac_lum_len = [0, 2, 1, 3, 3, 2, 4, 3, 5, 5, 4, 4, 0, 0, 1, 0x7D]
    ac_lum_val = [
        0x01, 0x02, 0x03, 0x00, 0x04, 0x11, 0x05, 0x12,
        0x21, 0x31, 0x41, 0x06, 0x13, 0x51, 0x61, 0x07,
        0x22, 0x71, 0x14, 0x32, 0x81, 0x91, 0xA1, 0x08,
        0x23, 0x42, 0xB1, 0xC1, 0x15, 0x52, 0xD1, 0xF0,
        0x24, 0x33, 0x62, 0x72, 0x82, 0x09, 0x0A, 0x16,
        0x17, 0x18, 0x19, 0x1A, 0x25, 0x26, 0x27, 0x28,
        0x29, 0x2A, 0x34, 0x35, 0x36, 0x37, 0x38, 0x39,
        0x3A, 0x43, 0x44, 0x45, 0x46, 0x47, 0x48, 0x49,
        0x4A, 0x53, 0x54, 0x55, 0x56, 0x57, 0x58, 0x59,
        0x5A, 0x63, 0x64, 0x65, 0x66, 0x67, 0x68, 0x69,
        0x6A, 0x73, 0x74, 0x75, 0x76, 0x77, 0x78, 0x79,
        0x7A, 0x83, 0x84, 0x85, 0x86, 0x87, 0x88, 0x89,
        0x8A, 0x92, 0x93, 0x94, 0x95, 0x96, 0x97, 0x98,
        0x99, 0x9A, 0xA2, 0xA3, 0xA4, 0xA5, 0xA6, 0xA7,
        0xA8, 0xA9, 0xAA, 0xB2, 0xB3, 0xB4, 0xB5, 0xB6,
        0xB7, 0xB8, 0xB9, 0xBA, 0xC2, 0xC3, 0xC4, 0xC5,
        0xC6, 0xC7, 0xC8, 0xC9, 0xCA, 0xD2, 0xD3, 0xD4,
        0xD5, 0xD6, 0xD7, 0xD8, 0xD9, 0xDA, 0xE1, 0xE2,
        0xE3, 0xE4, 0xE5, 0xE6, 0xE7, 0xE8, 0xE9, 0xEA,
        0xF1, 0xF2, 0xF3, 0xF4, 0xF5, 0xF6, 0xF7, 0xF8,
        0xF9, 0xFA
    ]
    
    # AC Chrominance
    ac_chr_len = [0, 2, 1, 2, 4, 4, 3, 4, 7, 5, 4, 4, 0, 1, 2, 0x77]
    ac_chr_val = [
        0x00, 0x01, 0x02, 0x03, 0x11, 0x04, 0x05, 0x21,
        0x31, 0x06, 0x12, 0x41, 0x51, 0x07, 0x61, 0x71,
        0x13, 0x22, 0x32, 0x81, 0x08, 0x14, 0x42, 0x91,
        0xA1, 0xB1, 0xC1, 0x09, 0x23, 0x33, 0x52, 0xF0,
        0x15, 0x62, 0x72, 0xD1, 0x0A, 0x16, 0x24, 0x34,
        0xE1, 0x25, 0xF1, 0x17, 0x18, 0x19, 0x1A, 0x26,
        0x27, 0x28, 0x29, 0x2A, 0x35, 0x36, 0x37, 0x38,
        0x39, 0x3A, 0x43, 0x44, 0x45, 0x46, 0x47, 0x48,
        0x49, 0x4A, 0x53, 0x54, 0x55, 0x56, 0x57, 0x58,
        0x59, 0x5A, 0x63, 0x64, 0x65, 0x66, 0x67, 0x68,
        0x69, 0x6A, 0x73, 0x74, 0x75, 0x76, 0x77, 0x78,
        0x79, 0x7A, 0x82, 0x83, 0x84, 0x85, 0x86, 0x87,
        0x88, 0x89, 0x8A, 0x92, 0x93, 0x94, 0x95, 0x96,
        0x97, 0x98, 0x99, 0x9A, 0xA2, 0xA3, 0xA4, 0xA5,
        0xA6, 0xA7, 0xA8, 0xA9, 0xAA, 0xB2, 0xB3, 0xB4,
        0xB5, 0xB6, 0xB7, 0xB8, 0xB9, 0xBA, 0xC2, 0xC3,
        0xC4, 0xC5, 0xC6, 0xC7, 0xC8, 0xC9, 0xCA, 0xD2,
        0xD3, 0xD4, 0xD5, 0xD6, 0xD7, 0xD8, 0xD9, 0xDA,
        0xE2, 0xE3, 0xE4, 0xE5, 0xE6, 0xE7, 0xE8, 0xE9,
        0xEA, 0xF2, 0xF3, 0xF4, 0xF5, 0xF6, 0xF7, 0xF8,
        0xF9, 0xFA
    ]

    write_marker(f, 0xC4)
    total_len = 2 + (17+len(dc_lum_val)) + (17+len(ac_lum_val)) + (17+len(dc_chr_val)) + (17+len(ac_chr_val))
    f.write(struct.pack(">H", total_len))

    # DC 0 (Lum)
    f.write(bytes([0x00]))
    f.write(bytes(dc_lum_len))
    f.write(bytes(dc_lum_val))

    # AC 0 (Lum)
    f.write(bytes([0x10]))
    f.write(bytes(ac_lum_len))
    f.write(bytes(ac_lum_val))

    # DC 1 (Chr)
    f.write(bytes([0x01]))
    f.write(bytes(dc_chr_len))
    f.write(bytes(dc_chr_val))

    # AC 1 (Chr)
    f.write(bytes([0x11]))
    f.write(bytes(ac_chr_len))
    f.write(bytes(ac_chr_val))

def write_sos(f):
    write_marker(f, 0xDA)
    # Length = 12
    f.write(struct.pack(">H", 12))
    f.write(bytes([3])) # 3 Components
    f.write(bytes([1, 0x00, 2, 0x11, 3, 0x11]))
    f.write(bytes([0, 63, 0])) 

def read_hex_file(filepath):
    bits = ""
    if not os.path.exists(filepath):
        print(f"Error: File {filepath} not found.")
        return ""
    
    with open(filepath, 'r') as f:
        for line in f:
            line = line.strip()
            if line.startswith("[") or not line:
                continue
            val = int(line, 16)
            bits += f"{val:016b}"
    return bits

def bits_to_bytes(bits):
    while len(bits) % 8 != 0: 
        bits += '1' 
    byte_array = bytearray()
    for i in range(0, len(bits), 8):
        byte_val = int(bits[i:i+8], 2)
        byte_array.append(byte_val)
        if byte_val == 0xFF:
            byte_array.append(0x00)
    return byte_array

if __name__ == "__main__":
    if not os.path.exists("hw_output"):
        os.makedirs("hw_output")

    y_bits  = read_hex_file("hw_output/Foward/huffman/Y_block_0.hex")   
    cb_bits = read_hex_file("hw_output/Foward/huffman/Cb_block_0.hex")
    cr_bits = read_hex_file("hw_output/Foward/huffman/Cr_block_0.hex")
    
    print(f"Y Bits Length: {len(y_bits)}")
    print(f"Cb Bits Length: {len(cb_bits)}")
    print(f"Cr Bits Length: {len(cr_bits)}")

    all_bits = y_bits + cb_bits + cr_bits
    scan_data = bits_to_bytes(all_bits)
    
    with open(OUTPUT_FILE, 'wb') as f:
        write_marker(f, 0xD8)       
        write_dqt(f)                
        write_sof0(f, RAW_WIDTH, RAW_HEIGHT)  
        write_dht(f)                
        write_sos(f)                
        f.write(scan_data)          
        write_marker(f, 0xD9)       
    
    compressed_size = os.path.getsize(OUTPUT_FILE)
    
    print("-" * 40)
    print(f"Success! JPEG Generated: {OUTPUT_FILE}")
    print(f"Original Raw Size (8x8x3): {RAW_SIZE} bytes")
    print(f"Compressed JPEG Size:      {compressed_size} bytes")
    
    if compressed_size > 0:
        ratio = RAW_SIZE / compressed_size
        saving = (1 - (compressed_size / RAW_SIZE)) * 100
        print(f"Compression Ratio:         {ratio:.2f}:1")
        print(f"Space Saving:              {saving:.2f}%")
        
    print("-" * 40)