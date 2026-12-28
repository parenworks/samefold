"""Draw the Samefold wordmarks, icon and link-preview card from mark.svg and the site's font."""
from io import BytesIO
from pathlib import Path
from subprocess import check_output
from xml.etree import ElementTree as ET

from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.pens.transformPen import TransformPen
from fontTools.ttLib import TTFont
from fontTools.varLib.instancer import instantiateVariableFont
from PIL import Image

HERE = Path(__file__).resolve().parent
NS = 'http://www.w3.org/2000/svg'
ET.register_namespace('', NS)
mark = ET.tostring(ET.parse(HERE / 'mark.svg').find(f'{{{NS}}}g'), encoding='unicode')


def outline(text, weight, size, spacing):
    face = TTFont(HERE.parent / 'site' / 'fonts' / 'manrope.woff2')
    instantiateVariableFont(face, {'wght': weight}, inplace=True)
    scale, glyphs, x = size / face['head'].unitsPerEm, face.getGlyphSet(), 0
    pen = SVGPathPen(glyphs, ntos=lambda n: f'{n:.2f}')
    for char in text:
        glyph = glyphs[face.getBestCmap()[ord(char)]]
        glyph.draw(TransformPen(pen, (scale, 0, 0, -scale, x, 0)))
        x += glyph.width * scale + spacing
    return pen.getCommands()


def svg(w, h, content):
    return (f'<svg xmlns="{NS}" viewBox="0 0 {w} {h}" width="{w}" height="{h}" '
            f'role="img" aria-label="Samefold"><title>Samefold</title>{content}</svg>\n')


def png(source, width, path):
    Image.open(BytesIO(check_output(['rsvg-convert', '-w', str(width)], input=source.encode()))).save(path)


INK, PAPER = '#221a24', '#fff8f4'
name = outline('samefold', 700, 82, -3.4)
lockup = {ink: f'{mark}<path transform="translate(116 75)" fill="{ink}" d="{name}"/>' for ink in (INK, PAPER)}
(HERE / 'samefold.svg').write_text(svg(480, 96, lockup[INK]))
(HERE / 'samefold-dark.svg').write_text(svg(480, 96, lockup[PAPER]))
png(svg(120, 120, f'<rect width="120" height="120" rx="26" fill="{INK}"/><g transform="translate(24 24) scale(.75)">{mark}</g>'),
    512, HERE / 'icon.png')
caption = outline('Same folder. Every device.', 500, 34, -.4)
png(svg(1280, 640, f'<rect width="1280" height="640" fill="{INK}"/>'
        f'<g transform="translate(760 40) scale(6.4)" opacity=".16">{mark}</g>'
        f'<g transform="translate(96 214) scale(1.3)">{lockup[PAPER]}</g>'
        f'<path transform="translate(100 436)" fill="#ffb8a3" d="{caption}"/>'), 1280, HERE / 'social.png')
