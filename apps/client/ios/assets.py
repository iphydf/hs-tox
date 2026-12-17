#!/usr/bin/env python3
"""Make an asset catalog for iOS from Android's vector drawables.

Usage: assets.py DRAWABLES CATALOG LAUNCHER.svg

CATALOG gets an image for each icon, and an app icon that is still missing its
icon.png. LAUNCHER.svg is the picture for it.
"""

import json
import sys
import xml.etree.ElementTree as ET
from pathlib import Path

ANDROID = "{http://schemas.android.com/apk/res/android}"
INFO = {"author": "xcode", "version": 1}


def attribute(node: ET.Element, name: str, default: str = "") -> str:
    return node.get(ANDROID + name, default)


def colour(value: str) -> str:
    """Return a colour for SVG. Icons with a colour from Android get a tint."""
    return value if value.startswith("#") else "#000000"


def shapes(node: ET.Element) -> str:
    """Convert the paths and groups in a drawable."""
    out = ""
    for child in node:
        if child.tag == "group":
            pivot = [float(attribute(child, f"pivot{axis}", "0")) for axis in "XY"]
            move = [float(attribute(child, f"translate{axis}", "0")) for axis in "XY"]
            scale = [attribute(child, f"scale{axis}", "1") for axis in "XY"]
            transform = (f"translate({move[0] + pivot[0]} {move[1] + pivot[1]}) scale({scale[0]} {scale[1]})"
                         f" translate({-pivot[0]} {-pivot[1]})")
            out += f'<g transform="{transform}">{shapes(child)}</g>'
        elif child.tag == "path":
            style = {"fill": colour(fill) if (fill := attribute(child, "fillColor")) else "none"}
            if attribute(child, "fillType") == "evenOdd":
                style["fill-rule"] = "evenodd"
            if stroke := attribute(child, "strokeColor"):
                style["stroke"] = colour(stroke)
                style["stroke-width"] = attribute(child, "strokeWidth", "0")
                style["stroke-linecap"] = attribute(child, "strokeLineCap", "butt")
                style["stroke-linejoin"] = attribute(child, "strokeLineJoin", "miter")
            attributes = "".join(f' {name}="{value}"' for name, value in style.items())
            out += f'<path{attributes} d="{attribute(child, "pathData")}"/>'
        else:
            raise ValueError(f"can't convert <{child.tag}>")
    return out


def svg(width: str, height: str, box: str, content: str) -> str:
    return f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" viewBox="{box}">{content}</svg>\n'


def main() -> None:
    drawables, catalog, launcher = map(Path, sys.argv[1:])
    icon = catalog / "AppIcon.appiconset"
    icon.mkdir(parents=True)
    (catalog / "Contents.json").write_text(json.dumps({"info": INFO}))
    (icon / "Contents.json").write_text(json.dumps({
        "images": [{"filename": "icon.png", "idiom": "universal", "platform": "ios", "size": "1024x1024"}],
        "info": INFO,
    }))

    def parsed(name: str) -> ET.Element:
        return ET.parse(drawables / f"{name}.xml").getroot()

    # Android shows the middle 72 of the 108 dp of a launcher icon.
    launcher.write_text(svg("1024", "1024", "18 18 72 72",
                            shapes(parsed("ic_launcher_background")) + shapes(parsed("ic_launcher_foreground"))))
    for path in sorted(drawables.glob("*.xml")):
        if path.stem.startswith("ic_launcher"):
            continue
        root = parsed(path.stem)
        size = [attribute(root, side).removesuffix("dp") for side in ("width", "height")]
        box = f"0 0 {attribute(root, 'viewportWidth')} {attribute(root, 'viewportHeight')}"
        image = catalog / f"{path.stem}.imageset"
        image.mkdir()
        (image / f"{path.stem}.svg").write_text(svg(size[0], size[1], box, shapes(root)))
        (image / "Contents.json").write_text(json.dumps({
            "images": [{"filename": f"{path.stem}.svg", "idiom": "universal"}],
            "info": INFO,
            "properties": {
                "preserves-vector-representation": True,
                # Keep the original colours if there is no tint.
                "template-rendering-intent": "template" if attribute(root, "tint") else "original",
            },
        }))


if __name__ == "__main__":
    main()
