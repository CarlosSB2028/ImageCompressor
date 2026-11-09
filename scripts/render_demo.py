#!/usr/bin/env python3
"""Generate a synthetic test image, run ./imageCompressor on it for several color counts, and render a before/after montage.
Usage: scripts/render_demo.py <imageCompressor-binary> <output.png>   (needs Pillow)"""
import math, subprocess, sys, tempfile, os
from PIL import Image, ImageDraw

binary, out_png = sys.argv[1], sys.argv[2]
W = H = 96
src = Image.new("RGB", (W, H)); d = ImageDraw.Draw(src)
for y in range(H):
    for x in range(W):
        src.putpixel((x, y), (int(255 * x / W), int(120 + 100 * math.sin(y / 14)), int(255 * (1 - x / W))))
d.ellipse((20, 20, 76, 76), fill=(240, 200, 30)); d.rectangle((38, 38, 58, 58), fill=(20, 20, 60))

def compress(img, n):
    with tempfile.NamedTemporaryFile("w", suffix=".txt", delete=False) as f:
        for x in range(W):
            for y in range(H):
                r, g, b = img.getpixel((x, y)); f.write(f"({x},{y}) ({r},{g},{b})\n")
        path = f.name
    out = subprocess.run([binary, "-n", str(n), "-l", "1", "-f", path], capture_output=True, text=True, check=True).stdout
    os.unlink(path)
    res = Image.new("RGB", (W, H)); centroid = None; lines = out.splitlines(); i = 0
    while i < len(lines):
        if lines[i] == "--":
            centroid = tuple(int(v) for v in lines[i + 1].strip("()").split(",")); i += 3; continue
        if lines[i].startswith("("):
            pos = lines[i].split(")")[0].strip("(").split(",")
            res.putpixel((int(pos[0]), int(pos[1])), centroid)
        i += 1
    return res

counts = [2, 4, 8, 16]
scale = 3
sheet = Image.new("RGB", (W * scale * (len(counts) + 1) + 10 * len(counts), H * scale + 24), (255, 255, 255))
sd = ImageDraw.Draw(sheet)
tiles = [("original", src)] + [(f"-n {n}", compress(src, n)) for n in counts]
for k, (label, im) in enumerate(tiles):
    x0 = k * (W * scale + 10)
    sheet.paste(im.resize((W * scale, H * scale), Image.NEAREST), (x0, 24)); sd.text((x0 + 4, 6), label, fill=(0, 0, 0))
sheet.save(out_png); print("wrote", out_png)
