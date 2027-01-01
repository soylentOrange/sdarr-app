"""Make the exported web app installable: icons, offline start, and updates.

Adds the files of tools/web to the site and lists all files needed by the app, so that they can
be stored by the web browser. The build is a checksum of these files, so it only changes when
the app changes.

usage: python make_installable.py <folder of the site> <version>
"""
import hashlib
import json
import re
import shutil
import sys
from pathlib import Path

site, version = Path(sys.argv[1]), sys.argv[2]
web = Path(__file__).parent / "web"

# files of R and shinylive that are not used by the app
NOT_USED = re.compile(
    r"(^|/)(help|doc)\.(data\.gz|js\.metadata)$|\.(map|bak|cjs|mjs)$|^edit/|^shinylive/pyright/|^shinylive/pyodide/"
    r"|^shinylive/(Editor|run-python-blocks)\.js$|^shinylive/examples\.json$"
    r"|/usr/share/(proj|gdal)\.|/fonts/NotoSerif"
)
HEAD = """    <meta name="sdarr-app" data-version="{version}" data-build="{build}" />
    <meta name="description" content="{description}" />
    <meta name="theme-color" content="#ffffff" />
    <link rel="manifest" href="./manifest.webmanifest" />
    <link rel="icon" href="./favicon.ico" sizes="32x32" />
    <link rel="icon" href="./favicon.svg" type="image/svg+xml" />
    <link rel="apple-touch-icon" href="./apple-touch-icon.png" />
    <link rel="stylesheet" href="./install.css" />
    <script src="./install.js"></script>
"""


def describe(path):
    data = path.read_bytes()
    return {"sha256": hashlib.sha256(data).hexdigest(), "size": len(data)}


if (site / "version.json").exists():
    sys.exit("The site is already installable.")
for path in web.iterdir():
    if path.name != "worker.js":
        shutil.copy(path, site / path.name)

names = sorted(path.relative_to(site).as_posix() for path in site.rglob("*") if path.is_file())
names = [name for name in names if not NOT_USED.search(name) and name != "shinylive-sw.js"]
files = {name: describe(site / name) for name in names}

worker, shinylive = (web / "worker.js").read_text("utf-8"), (site / "shinylive-sw.js").read_text("utf-8")
content = json.dumps([version, files, worker, shinylive], sort_keys=True)
build = hashlib.sha256(content.encode()).hexdigest()[:12]

index = site / "index.html"
html = index.read_text("utf-8")
assert html.count("</head>") == 1
description = json.loads((web / "manifest.webmanifest").read_text("utf-8"))["description"]
head = HEAD.format(version=version, build=build, description=description)
index.write_text(html.replace("</head>", head + "  </head>"), "utf-8", newline="\n")
files["index.html"] = describe(index)

worker = worker.replace("{{BUILD}}", build).replace("{{FILES}}", json.dumps(files, indent=0))
(site / "shinylive-sw.js").write_text(worker + shinylive, "utf-8", newline="\n")
(site / "version.json").write_text(json.dumps({"version": version, "build": build}) + "\n", "utf-8")

size = sum(file["size"] for file in files.values()) / 1e6
print(f"Version {version}, build {build}: {len(files)} files with {size:.1f} MB are stored for offline use")
