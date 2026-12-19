"""stage_sheet.py -> apps/dance/server/src/main/resources/dance/stage-sheet.pdf (via headless Chrome).

A printable page for sketching formations by hand: four stages per US Letter page, landscape. It
works for any stage size: there's no grid of squares, only the centre lines and quarter lines, and
the app scales whatever is drawn to the stage's real measurements. Heavy corner brackets, the
printed box numbers and the AUDIENCE edge are what the app looks for in a photo, so they're bold;
everything inside the box is pale so pencil stands out.

    python3 apps/dance/tools/stage_sheet.py
"""
import pathlib, subprocess, tempfile

PAGE_W, PAGE_H = 792, 612        # US Letter, landscape, in points
MARGIN, GUTTER_X, GUTTER_Y = 30, 34, 12
ASPECT = 1.4                     # box width : depth (a typical stage); drawings are scaled to the real one
WRITE, BACK, AUD = 22, 13, 18    # rows above and below each box
FOOT = 20

col_w = (PAGE_W - 2 * MARGIN - GUTTER_X) / 2
row_h = (PAGE_H - 2 * MARGIN - FOOT - GUTTER_Y) / 2
box_h = min(row_h - WRITE - BACK - AUD, (col_w - 16) / ASPECT)
box_w = box_h * ASPECT
FONT = "font-family='Helvetica, Arial, sans-serif'"


def stage(n, x, y):
    """Box number n with its top-left corner at (x, y)."""
    w, h, o = box_w, box_h, []
    cx, cy = x + w / 2, y + h / 2
    # The write-in line and the printed box number.
    ty = y - BACK - 8
    o.append(f"<circle cx='{x + 9}' cy='{ty - 4}' r='9' fill='#000'/>")
    o.append(f"<text x='{x + 9}' y='{ty}' {FONT} font-size='12' font-weight='700' fill='#fff' text-anchor='middle'>{n}</text>")
    o.append(f"<text x='{x + 24}' y='{ty}' {FONT} font-size='9.5' fill='#444'>Formation</text>")
    o.append(f"<line x1='{x + 70}' y1='{ty + 1}' x2='{x + w * 0.58}' y2='{ty + 1}' stroke='#999' stroke-width='0.6'/>")
    o.append(f"<text x='{x + w * 0.62}' y='{ty}' {FONT} font-size='9.5' fill='#444'>Counts</text>")
    o.append(f"<line x1='{x + w * 0.62 + 36}' y1='{ty + 1}' x2='{x + w}' y2='{ty + 1}' stroke='#999' stroke-width='0.6'/>")
    o.append(f"<text x='{cx}' y='{y - 4}' {FONT} font-size='7.5' letter-spacing='1.5' fill='#888' text-anchor='middle'>BACK OF STAGE</text>")
    # Pale guides: quarter lines dotted, centre lines dashed.
    for f in (0.25, 0.75):
        o.append(f"<line x1='{x + w * f}' y1='{y}' x2='{x + w * f}' y2='{y + h}' stroke='#cfcfcf' stroke-width='0.6' stroke-dasharray='1 3'/>")
        o.append(f"<line x1='{x}' y1='{y + h * f}' x2='{x + w}' y2='{y + h * f}' stroke='#cfcfcf' stroke-width='0.6' stroke-dasharray='1 3'/>")
    o.append(f"<line x1='{cx}' y1='{y}' x2='{cx}' y2='{y + h}' stroke='#b0b0b0' stroke-width='0.7' stroke-dasharray='5 3'/>")
    o.append(f"<line x1='{x}' y1='{cy}' x2='{x + w}' y2='{cy}' stroke='#b0b0b0' stroke-width='0.7' stroke-dasharray='5 3'/>")
    # The edge of the stage, then heavy brackets on each corner.
    o.append(f"<rect x='{x}' y='{y}' width='{w}' height='{h}' fill='none' stroke='#000' stroke-width='1.2'/>")
    k = 16
    for (px, py, dx, dy) in [(x, y, 1, 1), (x + w, y, -1, 1), (x + w, y + h, -1, -1), (x, y + h, 1, -1)]:
        o.append(f"<path d='M{px} {py + dy * k} L{px} {py} L{px + dx * k} {py}' fill='none' stroke='#000' stroke-width='4.5' stroke-linecap='square'/>")
    # The audience side, bold, so a photo the wrong way up is still read right.
    o.append(f"<rect x='{x}' y='{y + h + 4}' width='{w}' height='{12}' fill='#000'/>")
    o.append(f"<text x='{cx}' y='{y + h + 13.2}' {FONT} font-size='8.5' font-weight='700' letter-spacing='3' fill='#fff' text-anchor='middle'>▼  AUDIENCE  ▼</text>")
    return o


def page():
    o = [f"<svg xmlns='http://www.w3.org/2000/svg' width='{PAGE_W}pt' height='{PAGE_H}pt' viewBox='0 0 {PAGE_W} {PAGE_H}'>",
         f"<rect width='{PAGE_W}' height='{PAGE_H}' fill='#fff'/>"]
    for i in range(4):
        r, c = divmod(i, 2)
        cell_x = MARGIN + c * (col_w + GUTTER_X)
        cell_y = MARGIN + r * (row_h + GUTTER_Y)
        o += stage(i + 1, cell_x + (col_w - box_w) / 2, cell_y + WRITE + BACK)
    o.append(f"<text x='{PAGE_W / 2}' y='{PAGE_H - MARGIN + 4}' {FONT} font-size='9' fill='#555' text-anchor='middle'>"
             "Write each dancer’s number where they stand, and circle it. Fill the stages in order, 1 to 4. "
             "Cross out or erase mistakes. Then photograph the whole page from above.</text>")
    o.append("</svg>")
    return "\n".join(o)


if __name__ == "__main__":
    root = pathlib.Path(__file__).resolve().parents[1]
    out = root / "server/src/main/resources/dance/stage-sheet.pdf"
    svg = page()
    (pathlib.Path(tempfile.gettempdir()) / "stage-sheet.svg").write_text(svg)
    html = ("<!doctype html><html><head><meta charset='utf-8'><style>@page{size:11in 8.5in;margin:0}"
            "html,body{margin:0}svg{display:block;width:11in;height:8.5in}</style></head><body>" + svg + "</body></html>")
    with tempfile.TemporaryDirectory() as d:
        src = pathlib.Path(d) / "sheet.html"
        src.write_text(html)
        chrome = "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
        subprocess.run([chrome, "--headless=new", "--disable-gpu", "--no-pdf-header-footer",
                        f"--print-to-pdf={out}", src.as_uri()], check=True, capture_output=True)
    print(f"wrote {out}")
