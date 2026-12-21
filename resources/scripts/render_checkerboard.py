# Render > Checkerboard
# (fr) Rendu > Damier
# (es) Renderizar > Tablero de ajedrez
# (de) Rendering > Schachbrett
from lazpaint import tools, image, layer, dialog

translation = dialog.translate_dict(["Square size"])

size = int(dialog.input_value(translation["Square size"] + " (px)", 32))
if size < 1:
  exit()

width, height = image.get_size()
fore = tools.get_fore_color()
back = tools.get_back_color()
# one row of squares starting with the pen color, and one starting with the back color
def band(first, second):
  scanline = [(first if (x // size) % 2 == 0 else second) for x in range(width)]
  return [scanline] * size

band_even = band(fore, back)
band_odd = band(back, fore)

image.do_begin()
layer.new()
layer.set_name(dialog.get_script_name())
for row, y in enumerate(range(0, height, size)):
  rows = min(size, height - y)
  layer.put_image(0, y, (band_even if row % 2 == 0 else band_odd)[:rows])
image.do_end()
