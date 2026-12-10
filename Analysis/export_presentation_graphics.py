import base64
import json
from pathlib import Path

output = Path("presentation/graphics")
output.mkdir(parents=True, exist_ok=True)

graphics = {
    "analysis_atus.ipynb": {
        26: ("1A", "png"),
        41: ("3A", "png"),
        63: ("4C", "html"),
        99: ("5C", "html"),
    },
    "analysis_detailed.ipynb": {9: ("6A", "png"), 18: ("7A", "png")},
    "analysis_demographics.ipynb": {
        12: ("8A", "png"),
        17: ("8C", "html"),
        22: ("9A", "png"),
    },
}

for notebook, cells in graphics.items():
    nb = json.loads(Path(notebook).read_text(encoding="utf-8"))

    for cell_number, (name, extension) in cells.items():
        cell = nb["cells"][cell_number - 1]

        mime_type = "image/png" if extension == "png" else "text/html"

        for result in cell.get("outputs", []):
            data = result.get("data", {})

            if mime_type in data:
                content = data[mime_type]

                if isinstance(content, list):
                    content = "".join(content)

                destination = output / f"{name}.{extension}"

                if extension == "png":
                    destination.write_bytes(base64.b64decode(content))
                else:
                    destination.write_text(content, encoding="utf-8")

                print(f"Exported {destination}")
                break
        else:
            raise ValueError(f"No matching graphic in {notebook}, cell {cell_number}")
