# Render > Isometric grid
# (fr) Rendu > Grille isométrique
# (es) Renderizar > Cuadrícula isométrica
# (de) Rendering > Isometrisches Raster
from lazpaint import tools, image, layer, dialog
import math

translation = dialog.translate_dict(["Cell width"])

cell_width = float(dialog.input_value(translation["Cell width"] + " (px)", 40))
if cell_width < 2:
  exit()

width, height = image.get_size()
# Equilateral triangles: vertical lines every cell_width pixels, and lines at
# +30° and -30° crossing them on the same points.
slope = math.tan(math.radians(30))
step_y = 2 * cell_width * slope  # vertical distance between two parallel slanted lines

image.do_begin()
layer.new()
layer.set_name(dialog.get_script_name())
tools.choose(tools.PEN)

x = 0.0
while x < width:
  tools.mouse([(x, -1), (x, height)])
  x += cell_width

# slanted lines going through (0, y), extended so that they cover the canvas
span = width * slope
y = -math.ceil(span / step_y) * step_y
while y < height + span:
  tools.mouse([(-1, y - slope), (width, y + width * slope)])
  tools.mouse([(-1, y + slope), (width, y - width * slope)])
  y += step_y
image.do_end()
