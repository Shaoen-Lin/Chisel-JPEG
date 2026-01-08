import numpy as np
import re

def calculate_psnr():
    print("=== Debugging Block 0 (Y Component) ===")
    
    # =========================================================
    # 1. 讀取標準答案 (Original Y Block)
    #    路徑保留: hw_output/y_block_0.txt
    # =========================================================
    ref_pixels = []
    try:
        with open("hw_output/y_block_0.txt", "r") as f:
            for line in f:
                # 移除註解或標頭，只抓取數字
                # 支援: 一行一個數字 OR 一行多個數字 (空格分隔)
                clean_line = line.strip()
                # 簡單過濾: 如果包含 '---' 或是空行則跳過
                if not clean_line or clean_line.startswith("---") or clean_line.startswith("["):
                    continue
                
                # 使用 Regex 抓取所有數字 (包含負號)
                nums = re.findall(r'-?\d+', clean_line)
                for n in nums:
                    ref_pixels.append(int(n))
        
        ref_pixels = np.array(ref_pixels[:64]) # 只取前 64 個
            
        print(f"Loaded Reference Y Block: {len(ref_pixels)} pixels")
        if len(ref_pixels) > 0:
            print(f"Reference Sample (First 8): {ref_pixels[:8]}")
        else:
            print("Warning: Reference file is empty or parsing failed.")
            return

    except Exception as e:
        print(f"Error loading reference: {e}")
        return

    # =========================================================
    # 2. 讀取硬體解碼結果 (Decoded Output)
    #    路徑保留: hw_output/FullDecodeTest/dump_idct.txt
    # =========================================================
    hw_pixels = []
    try:
        with open("hw_output/FullDecodeTest/dump_idct.txt", "r") as f:
            for line in f:
                clean_line = line.strip()
                # 過濾掉 Scala 輸出的標頭 (例如 "--- Cycle 90 (Final) ---")
                if not clean_line or clean_line.startswith("---") or "Cycle" in clean_line:
                    continue
                
                # 解析一行內的多個數字 (支援 Scala write2D 的空格分隔格式)
                # 使用 Regex 比較保險，能處理多餘空格
                nums = re.findall(r'-?\d+', clean_line)
                for n in nums:
                    hw_pixels.append(int(n))
        
        # 確保有讀到資料
        if len(hw_pixels) == 0:
            print("Error: No pixel data found in hardware dump output.")
            return

        hw_pixels = np.array(hw_pixels[:64]) # 只取前 64 個 (對應 Block 0)
            
        print(f"Loaded Hardware Output: {len(hw_pixels)} pixels")
        print(f"Hardware Raw Sample (First 8): {hw_pixels[:8]}")
        
    except Exception as e:
        print(f"Error loading decoded output: {e}")
        return

    # =========================================================
    # 3. 計算 MSE 與 PSNR
    # =========================================================
    
    # 確保兩者長度一致，避免 broadcasting 錯誤
    if len(ref_pixels) != len(hw_pixels):
        print(f"Error: Size mismatch! Ref: {len(ref_pixels)}, HW: {len(hw_pixels)}")
        # 嘗試截斷到較短的長度以進行 debug 計算
        min_len = min(len(ref_pixels), len(hw_pixels))
        ref_pixels = ref_pixels[:min_len]
        hw_pixels = hw_pixels[:min_len]

    mse = np.mean((ref_pixels - hw_pixels) ** 2)
    
    if mse == 0:
        psnr = 100.0 # 無限大
    else:
        max_pixel = 255.0
        psnr = 20 * np.log10(max_pixel / np.sqrt(mse))

    print("\n=== Result ===")
    print(f"MSE: {mse:.4f}")
    print(f"PSNR: {psnr:.4f} dB")
    
    if psnr > 30:
        print(">> SUCCESS! Decoding is perfect/high quality.")
    elif psnr > 20:
        print(">> GOOD. Minor errors likely due to integer rounding.")
    else:
        print(">> FAIL. Something is still wrong.")

if __name__ == "__main__":
    calculate_psnr()