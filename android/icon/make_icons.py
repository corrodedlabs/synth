"""Draws app icons from android/icon/kalamkari-master.png (Play Store 512, Android adaptive
foreground, web favicons/PWA icons) and the monochrome themed layer from the app's ensō and font.
Needs Pillow. Run from the repository root:

    python3 android/icon/make_icons.py
"""
from pathlib import Path
from PIL import Image, ImageChops, ImageDraw, ImageFilter, ImageFont

ROOT = Path(__file__).resolve().parents[2]
RES = ROOT / "android/app/src/main/res"
FONT = RES / "font/cormorant_garamond.ttf"
ENSO = RES / "drawable-nodpi/enso.png"
MASTER = ROOT / "android/icon/kalamkari-master.png"
OUT_STORE = ROOT / "android/icon/store"
OUT_WEB = ROOT / "app/public/icons"

INK = (0x3B, 0x2F, 0x2A)
RED = (0xA3, 0x3C, 0x2E)
PAPER = (0xEB, 0xDA, 0xBD)


def font(size, weight="Bold"):
    f = ImageFont.truetype(str(FONT), size)
    f.set_variation_by_name(weight)
    return f


def enso_alpha(size):
    """The brush circle as an alpha mask: dark paint becomes opaque."""
    image = Image.open(ENSO).convert("RGBA").resize((size, size), Image.LANCZOS)
    return ImageChops.multiply(ImageChops.invert(image.convert("L")), image.getchannel("A"))


def mark(size, enso_color=RED, text_color=INK):
    """The ensō with "28" inside, on a transparent square. It fills the square edge to edge."""
    image = Image.new("RGBA", (size, size), (0, 0, 0, 0))
    ring = Image.new("RGBA", (size, size), enso_color + (255,))
    ring.putalpha(enso_alpha(size))
    image.alpha_composite(ring)
    ImageDraw.Draw(image).text(
        (size / 2, size / 2 + size * 0.013), "28", font=font(round(size * 0.5)), fill=text_color, anchor="mm"
    )
    return image


def on_paper(size, mark_fraction):
    image = Image.new("RGBA", (size, size), PAPER + (255,))
    m = round(size * mark_fraction)
    image.alpha_composite(mark(m), ((size - m) // 2, (size - m) // 2))
    return image


def save_rgb(image, path):
    path.parent.mkdir(parents=True, exist_ok=True)
    image.convert("RGB").save(path, optimize=True)


def adaptive_mandala(size):
    """Crops the central Kalamkari mandala (inner 80%, excluding the square lotus border) and
    feathers it softly into transparent so Android circle/squircle masks never clip square corners."""
    src = Image.open(MASTER).convert("RGBA")
    w, h = src.size
    crop_frac = 0.80
    sx = round(w * (1 - crop_frac) / 2)
    sy = round(h * (1 - crop_frac) / 2)
    cropped = src.crop((sx, sy, w - sx, h - sy))
    draw_size = round(size * 0.64)
    resized = cropped.resize((draw_size, draw_size), Image.LANCZOS)
    mask = Image.new("L", (draw_size, draw_size), 0)
    pad = round(draw_size * 0.04)
    ImageDraw.Draw(mask).ellipse((pad, pad, draw_size - pad, draw_size - pad), fill=255)
    mask = mask.filter(ImageFilter.GaussianBlur(radius=max(1, round(draw_size * 0.025))))
    resized.putalpha(mask)
    canvas = Image.new("RGBA", (size, size), (0, 0, 0, 0))
    off = (size - draw_size) // 2
    canvas.alpha_composite(resized, (off, off))
    return canvas


def android():
    # Adaptive icon layers are 108 dp. Launchers crop to at most a 66 dp circle, so the mandala stays inside it.
    densities = {"mdpi": 1, "hdpi": 1.5, "xhdpi": 2, "xxhdpi": 3, "xxxhdpi": 4}
    for name, scale in densities.items():
        px = round(108 * scale)
        m = round(62 * scale)
        offset = ((px - m) // 2, (px - m) // 2)
        folder = RES / f"mipmap-{name}"
        folder.mkdir(exist_ok=True)
        adaptive_mandala(px).save(folder / "ic_launcher_foreground.png", optimize=True)
        # Themed icons (Android 13+) use only the alpha of this layer and tint it with the wallpaper colour.
        mono = Image.new("RGBA", (px, px), (0, 0, 0, 0))
        mono.alpha_composite(mark(m, (255, 255, 255), (255, 255, 255)), offset)
        mono.save(folder / "ic_launcher_monochrome.png", optimize=True)


def store():
    # Play's icon is a full square; Play rounds the corners itself.
    source = Image.open(MASTER).convert("RGB")
    save_rgb(source.resize((512, 512), Image.LANCZOS), OUT_STORE / "play-icon-512.png")


def web():
    # Web favicons & PWA icons match the Kalamkari Play Store icon.
    source = Image.open(OUT_STORE / "play-icon-512.png").convert("RGB")
    for size in (180, 192, 512):
        resized = source if source.size == (size, size) else source.resize((size, size), Image.LANCZOS)
        save_rgb(resized, OUT_WEB / f"icon-{size}.png")
    save_rgb(source.resize((64, 64), Image.LANCZOS), OUT_WEB / "favicon-64.png")
    # Multi-size favicon.ico at site root for browsers and crawlers that request /favicon.ico.
    source.save(
        ROOT / "app/public/favicon.ico",
        format="ICO",
        sizes=[(16, 16), (32, 32), (48, 48)],
    )
    # Maskable PWA icon: inner mandala centered in the 80% safe circle on matching parchment.
    maskable = Image.new("RGBA", (512, 512), PAPER + (255,))
    mandala = adaptive_mandala(512)
    maskable.alpha_composite(mandala)
    save_rgb(maskable, OUT_WEB / "icon-maskable-512.png")


if __name__ == "__main__":
    android()
    store()
    web()
