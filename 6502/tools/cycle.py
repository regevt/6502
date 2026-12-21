import math
import sys


delayMS = float(sys.argv[1])
frequency = 1.843 * 1000000

cycles = frequency * delayMS / 1000

print("Frequency: 1.843 MHz")
print("Time:", delayMS, "ms")
print("Cycles: ", math.ceil(cycles))


# MS=(C/F)

# Step 1: Converting Units
# - Frequency entered: 1.843 MHz
# - Converted to Hertz (Hz): 1.843 MHz × 1000000 = 1843000 Hz

# Step 2: Converting Units
# - Time entered: 0.043 ms
# - Converted to Seconds (s): 0.043 ms ÷ 1000 = 0.000042999999999999995 s

# Step 3: Applying Formula
# - Formula: Cycles = Frequency (Hz) × Time (s)
# - Calculation: 1843000 Hz × 0.000042999999999999995 s = 79.249 Cycles
