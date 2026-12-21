# Render > Hexagonal grid
# (fr) Rendu > Grille hexagonale
# (es) Renderizar > Cuadrícula hexagonal
# (de) Rendering > Sechseckiges Raster
from lazpaint import tools, image, layer, dialog
import math

translation = dialog.translate_dict(["Hexagon size"])

radius = float(dialog.input_value(translation["Hexagon size"] + " (px)", 30))
if radius < 2:
  exit()

width, height = image.get_size()
# hexagons with a vertex at the top: horizontal step sqrt(3)*radius, vertical step 1.5*radius
step_x = math.sqrt(3) * radius
step_y = 1.5 * radius
corners = [(math.cos(math.radians(90 + 60 * k)) * radius, -math.sin(math.radians(90 + 60 * k)) * radius) for k in range(7)]

image.do_begin()
layer.new()
layer.set_name(dialog.get_script_name())
tools.choose(tools.PEN)
for row in range(-1, int(height / step_y) + 2):
  for column in range(-1, int(width / step_x) + 2):
    cx = (column + (row % 2) / 2) * step_x
    cy = row * step_y
    tools.mouse([(cx + dx, cy + dy) for dx, dy in corners])
image.do_end()
