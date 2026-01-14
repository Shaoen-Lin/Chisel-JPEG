import math

def get_golden_idct(input_matrix_8x8):
    """
    純 Python 實作 2D IDCT (Type-II)，不依賴 Scipy。
    """
    output = [[0.0] * 8 for _ in range(8)]
    
    # 標準 IDCT 公式實作
    for x in range(8):
        for y in range(8):
            sum_val = 0.0
            for u in range(8):
                for v in range(8):
                    # Alpha 係數
                    Cu = (1.0 / math.sqrt(2)) if u == 0 else 1.0
                    Cv = (1.0 / math.sqrt(2)) if v == 0 else 1.0
                    
                    # IDCT 基底函數
                    term = input_matrix_8x8[u][v] * \
                           math.cos((2 * x + 1) * u * math.pi / 16) * \
                           math.cos((2 * y + 1) * v * math.pi / 16)
                    
                    sum_val += Cu * Cv * term
            
            output[x][y] = 0.25 * sum_val
            
    return output

# --- 你的測試輸入 ---
# input_matrix = [
#     [100, -20, 5, 0, 0, 0, 0, 0],
#     [0, 0, 0, 0, 0, 0, 0, 0],
#     [0, 0, 0, 0, 0, 0, 0, 0],
#     [0, 0, 0, 0, 0, 0, 0, 0],
#     [0, 0, 0, 0, 0, 0, 0, 0],
#     [0, 0, 0, 0, 0, 0, 0, 0],
#     [0, 0, 0, 0, 0, 0, 0, 0],
#     [0, 0, 0, 0, 0, 0, 0, 0]
# ]

input_matrix = [
    [-1232,  418,  560,   64,   24,  -40,    0,    0],
    [   12,  156,   56,  -19,   52,    0,    0,    0],
    [  -70,  481,  208,  -96, -160, -342,  -69,    0],
    [  -84,  -51,    0,    0,   51,    0,    0,    0],
    [   18,    0,  -37,    0,    0,    0,    0,    0],
    [  120,   35, -275,   64,    0,    0,    0,    0],
    [  -49,    0,    0,    0,    0,    0,    0,    0],
    [  -72,    0,    0,    0,    0,    0,    0,    0]
]
    
# 執行並印出
result = get_golden_idct(input_matrix)

print("--- Golden Output (Pure Python) ---")
print("Row 0 應該要是多少？")
for i, row in enumerate(result):
    # 格式化輸出，方便閱讀
    formatted = [f"{val:6.2f}" for val in row]
    print(f"Row {i}: {formatted}")

print("\n--- 硬體除錯參考 ---")
print(f"如果你輸入 DC=100，理論輸出應該約為 12.5")
print(f"你的硬體之前輸出 1，是因為多了 >> 3 (除以8) 的操作 (12.5 / 8 ≈ 1.5)")