# nbconvert config of `make notebooks` (quarto.mk): stores the PNG figures of a notebook as
# compact 256-color PNGs. Dithering keeps gradients smooth, so the figures look the same while
# the notebooks and the HTML and PDF sheets that embed them get much smaller. A transparent
# background is filled white. Needs Pillow in the Python environment of Jupyter.
# For a notebook saved from Jupyter or VS Code, without running it again (chapter folder):
#   jupyter nbconvert --to notebook --inplace --config ../_quarto/compact_png.py <notebook>
import base64
import io

from nbconvert.preprocessors import Preprocessor
from PIL import Image


def compact_png(png):
    im = Image.open(io.BytesIO(png))
    if im.mode not in ("RGB", "RGBA"):
        return png  # already a palette image
    # transparency (IRkernel draws on a transparent background) is flattened onto white,
    # the page colour of the sheets (light theme only, white PDF pages): no visible change
    rgb = Image.new("RGB", im.size, "white")
    rgb.paste(im, mask=im.getchannel("A") if im.mode == "RGBA" else None)
    palette = rgb.quantize(256, method=Image.Quantize.FASTOCTREE)
    buf = io.BytesIO()
    # keep the dpi: LaTeX uses it to size the figure in the PDF sheets
    rgb.quantize(palette=palette, dither=Image.Dither.FLOYDSTEINBERG).save(buf, "png", dpi=im.info.get("dpi", (72, 72)))
    return min(buf.getvalue(), png, key=len)


class CompactPNG(Preprocessor):
    def preprocess_cell(self, cell, resources, index):
        for output in cell.get("outputs", []):
            data = output.get("data", {})
            if "image/png" in data:
                png = base64.b64decode(data["image/png"])
                data["image/png"] = base64.b64encode(compact_png(png)).decode()
        return cell, resources


c = get_config()  # noqa: F821
c.Exporter.preprocessors = [CompactPNG]
