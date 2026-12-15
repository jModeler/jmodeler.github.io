"""Upscale a low resolution movie poster with several deep learning models.

Each model runs as its own subcommand so it can run in its own uv
environment. The grid subcommand assembles the comparison figures that the
blog post embeds. See the post for the full uv run commands, for example:

    uv run --no-project --with torch --with pillow --with super-image \\
      python upscale.py drln

Run every model you want, then run `python upscale.py grid` to build the
figures.
"""

import argparse
import os
import sys

from PIL import Image, ImageDraw, ImageFont

# --- Shared configuration ---------------------------------------------------

INPUT_IMAGE = "Gundamma_Katha.jpeg"
UPSCALE_FACTOR = 4
PIXEL_MAX = 255

# Model identifiers and weights.
DRLN_MODEL_ID = "eugenesiow/drln"
SWIN2SR_MODEL_ID = "caidas/swin2SR-realworld-sr-x4-64-bsrgan-psnr"
SD_MODEL_ID = "stabilityai/stable-diffusion-x4-upscaler"
GFPGAN_WEIGHTS_URL = (
    "https://github.com/TencentARC/GFPGAN/releases/download/"
    "v1.3.0/GFPGANv1.4.pth"
)
REALESRGAN_WEIGHTS_URL = (
    "https://github.com/xinntao/Real-ESRGAN/releases/download/"
    "v0.1.0/RealESRGAN_x4plus.pth"
)
REALESRGAN_WEIGHTS = "weights/RealESRGAN_x4plus.pth"

# Stable Diffusion upscaler settings.
SD_PROMPT = "a vintage printed movie poster"
SD_INFERENCE_STEPS = 50

# GFPGAN architecture settings for the v1.4 weights.
GFPGAN_ARCH = "clean"
GFPGAN_CHANNEL_MULTIPLIER = 2

# Output filenames, one per model, written next to the post. The order sets
# the layout of the comparison grid.
OUTPUTS = [
    ("Original", INPUT_IMAGE),
    ("DRLN (part 1)", "drln_4x.png"),
    ("Real-ESRGAN", "realesrgan_4x.png"),
    ("Swin2SR", "swin2sr_4x.png"),
    ("GFPGAN", "gfpgan.png"),
    ("SD x4", "sd_x4.png"),
]

# Figure layout.
GRID_COLUMNS = 3
GRID_TILE_HEIGHT = 420
CROP_COLUMNS = 3
CROP_DISPLAY_WIDTH = 360
LABEL_BAR_HEIGHT = 28
LABEL_FONT_SIZE = 18
LABEL_TEXT_PADDING = 6

# Normalized crop boxes (left, top, right, bottom) as fractions of the image
# size. Adjust these to frame a different face or text region.
FACE_CROP = (0.02, 0.30, 0.38, 0.58)
TEXT_CROP = (0.18, 0.66, 0.82, 0.81)


# --- Device helper ----------------------------------------------------------

def pick_device():
    import torch

    if torch.cuda.is_available():
        return "cuda"
    if torch.backends.mps.is_available():
        return "mps"
    return "cpu"


def _download(url, path):
    """Download a weights file to path once, then reuse it."""
    import urllib.request

    if not os.path.exists(path):
        os.makedirs(os.path.dirname(path) or ".", exist_ok=True)
        print(f"downloading {url}")
        urllib.request.urlretrieve(url, path)
    return path


# --- Individual models ------------------------------------------------------

def run_drln():
    from super_image import DrlnModel, ImageLoader

    image = Image.open(INPUT_IMAGE)
    model = DrlnModel.from_pretrained(DRLN_MODEL_ID, scale=UPSCALE_FACTOR)
    preds = model(ImageLoader.load_image(image))
    ImageLoader.save_image(preds, "drln_4x.png")
    print("wrote drln_4x.png")


def run_realesrgan():
    import numpy as np
    import torch
    from spandrel import ImageModelDescriptor, ModelLoader

    weights = _download(REALESRGAN_WEIGHTS_URL, REALESRGAN_WEIGHTS)
    device = pick_device()
    model = ModelLoader().load_from_file(weights)
    assert isinstance(model, ImageModelDescriptor)
    model.to(device).eval()

    image = Image.open(INPUT_IMAGE).convert("RGB")
    array = np.asarray(image).astype("float32") / PIXEL_MAX
    tensor = torch.from_numpy(array).permute(2, 0, 1).unsqueeze(0).to(device)
    with torch.no_grad():
        output = model(tensor)
    output = output.squeeze(0).permute(1, 2, 0).clamp(0, 1).cpu().numpy()
    pixels = (output * PIXEL_MAX).round().astype("uint8")
    Image.fromarray(pixels).save("realesrgan_4x.png")
    print("wrote realesrgan_4x.png")


def run_swin2sr():
    import numpy as np
    import torch
    from transformers import (
        Swin2SRForImageSuperResolution,
        Swin2SRImageProcessor,
    )

    processor = Swin2SRImageProcessor()
    model = Swin2SRForImageSuperResolution.from_pretrained(SWIN2SR_MODEL_ID)
    model.eval()
    image = Image.open(INPUT_IMAGE).convert("RGB")
    inputs = processor(image, return_tensors="pt")
    with torch.no_grad():
        reconstruction = model(**inputs).reconstruction
    array = reconstruction.squeeze().clamp(0, 1).cpu().numpy()
    array = np.moveaxis(array, 0, -1)
    pixels = (array * PIXEL_MAX).round().astype("uint8")
    Image.fromarray(pixels).save("swin2sr_4x.png")
    print("wrote swin2sr_4x.png")


def run_sdx4():
    import torch
    from diffusers import StableDiffusionUpscalePipeline

    device = pick_device()
    dtype = torch.float16 if device == "cuda" else torch.float32
    pipe = StableDiffusionUpscalePipeline.from_pretrained(
        SD_MODEL_ID, dtype=dtype
    ).to(device)
    # The x4 upscaler decodes a large latent, so the VAE self-attention can
    # need tens of GB in one buffer. Tiling the decode keeps that buffer small.
    pipe.enable_attention_slicing()
    pipe.vae.enable_tiling()
    image = Image.open(INPUT_IMAGE).convert("RGB")
    result = pipe(
        prompt=SD_PROMPT,
        image=image,
        num_inference_steps=SD_INFERENCE_STEPS,
    ).images[0]
    result.save("sd_x4.png")
    print("wrote sd_x4.png")


def run_gfpgan():
    import numpy as np
    from gfpgan import GFPGANer

    restorer = GFPGANer(
        model_path=GFPGAN_WEIGHTS_URL,
        upscale=UPSCALE_FACTOR,
        arch=GFPGAN_ARCH,
        channel_multiplier=GFPGAN_CHANNEL_MULTIPLIER,
    )
    # GFPGANer expects a BGR array, so reverse the channel axis both ways.
    image_bgr = np.array(Image.open(INPUT_IMAGE).convert("RGB"))[:, :, ::-1]
    _, _, restored_bgr = restorer.enhance(
        image_bgr, has_aligned=False, only_center_face=False, paste_back=True
    )
    Image.fromarray(restored_bgr[:, :, ::-1]).save("gfpgan.png")
    print("wrote gfpgan.png")


# --- Figure assembly --------------------------------------------------------

def _label_font():
    try:
        return ImageFont.truetype("DejaVuSans.ttf", LABEL_FONT_SIZE)
    except OSError:
        return ImageFont.load_default()


def _load_existing():
    """Return (label, image) pairs for every output file that exists."""
    found = []
    for label, path in OUTPUTS:
        if os.path.exists(path):
            found.append((label, Image.open(path).convert("RGB")))
        else:
            print(f"skipping missing {path}")
    return found


def _compose_tile(body, label):
    """Place a labeled bar under the image body and return the tile."""
    tile = Image.new(
        "RGB", (body.width, body.height + LABEL_BAR_HEIGHT), "white"
    )
    tile.paste(body, (0, 0))
    draw = ImageDraw.Draw(tile)
    draw.rectangle([0, body.height, body.width, tile.height], fill="black")
    draw.text(
        (LABEL_TEXT_PADDING, body.height + LABEL_TEXT_PADDING),
        label,
        fill="white",
        font=_label_font(),
    )
    return tile


def _tile_by_height(image, label, height):
    width = round(image.width * height / image.height)
    return _compose_tile(image.resize((width, height)), label)


def _tile_by_width(image, label, width):
    height = round(image.height * width / image.width)
    return _compose_tile(image.resize((width, height)), label)


def _crop_fraction(image, box):
    left, top, right, bottom = box
    return image.crop(
        (
            round(left * image.width),
            round(top * image.height),
            round(right * image.width),
            round(bottom * image.height),
        )
    )


def _assemble(tiles, columns, path):
    cell_width = max(tile.width for tile in tiles)
    cell_height = max(tile.height for tile in tiles)
    rows = (len(tiles) + columns - 1) // columns
    canvas = Image.new(
        "RGB", (cell_width * columns, cell_height * rows), "white"
    )
    for index, tile in enumerate(tiles):
        row, column = divmod(index, columns)
        x = column * cell_width + (cell_width - tile.width) // 2
        y = row * cell_height
        canvas.paste(tile, (x, y))
    canvas.save(path)


def build_figures():
    outputs = _load_existing()
    if not outputs:
        sys.exit("no model outputs found; run the models first")

    grid_tiles = [
        _tile_by_height(image, label, GRID_TILE_HEIGHT)
        for label, image in outputs
    ]
    _assemble(grid_tiles, GRID_COLUMNS, "shootout_grid.png")
    print("wrote shootout_grid.png")

    for box, path in ((FACE_CROP, "crop_faces.png"), (TEXT_CROP, "crop_text.png")):
        crop_tiles = [
            _tile_by_width(_crop_fraction(image, box), label, CROP_DISPLAY_WIDTH)
            for label, image in outputs
        ]
        _assemble(crop_tiles, CROP_COLUMNS, path)
        print(f"wrote {path}")


# --- Entry point ------------------------------------------------------------

COMMANDS = {
    "drln": run_drln,
    "realesrgan": run_realesrgan,
    "swin2sr": run_swin2sr,
    "sdx4": run_sdx4,
    "gfpgan": run_gfpgan,
    "grid": build_figures,
}


def main():
    parser = argparse.ArgumentParser(
        description="Upscale the poster with one model, or build the figures."
    )
    parser.add_argument("command", choices=sorted(COMMANDS))
    args = parser.parse_args()
    COMMANDS[args.command]()


if __name__ == "__main__":
    main()
