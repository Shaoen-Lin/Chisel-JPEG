import numpy as np
import re
import os

def load_pixels_from_file(filepath, is_ref=False):
    pixels = []
    if not os.path.exists(filepath):
        print(f"  [Warning] File not found: {filepath}")
        return np.array([])
    
    try:
        with open(filepath, "r") as f:
            for line in f:
                clean_line = line.strip()
                
                if not clean_line or clean_line.startswith("---") or "Cycle" in clean_line:
                    continue
                
                nums = re.findall(r'-?\d+', clean_line)
                for n in nums:
                    pixels.append(int(n))
        
        return np.array(pixels[:64])
    except Exception as e:
        print(f"  [Error] Failed to read {filepath}: {e}")
        return np.array([])

def calculate_mse_psnr(ref, hw, name):
    print(f"\n=== Component: {name} ===")
    
    if len(ref) == 0:
        print("  Reference data missing. Skipping.")
        return
    if len(hw) == 0:
        print("  Hardware output missing. Skipping.")
        return

    min_len = min(len(ref), len(hw))
    ref = ref[:min_len]
    hw = hw[:min_len]

    mse = np.mean((ref - hw) ** 2)
    
    if mse == 0:
        psnr = 100.0 
    else:
        max_pixel = 255.0
        psnr = 20 * np.log10(max_pixel / np.sqrt(mse))

    print(f"  MSE:  {mse:.4f}")
    print(f"  PSNR: {psnr:.4f} dB")

def main():
    base_hw_dir = "hw_output/TopFullDecode"
    
    tasks = [
        ("Y",  "hw_output/y_block_0.txt",  "Y"),
        ("Cb", "hw_output/cb_block_0.txt", "Cb"),
        ("Cr", "hw_output/cr_block_0.txt", "Cr")
    ]

    print("Starting PSNR Analysis for Y, Cb, Cr...")

    for name, ref_path, hw_subdir in tasks:
        hw_path = os.path.join(base_hw_dir, hw_subdir, "dump_idct.txt")
        
        ref_data = load_pixels_from_file(ref_path, is_ref=True)
        hw_data = load_pixels_from_file(hw_path)
        
        calculate_mse_psnr(ref_data, hw_data, name)

if __name__ == "__main__":
    main()