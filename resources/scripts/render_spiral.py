# Render > Spiral
# (fr) Rendu > Spirale
# (es) Renderizar > Espiral
# (de) Rendering > Spirale
from lazpaint import tools, image, layer, dialog
import math

translation = dialog.translate_dict(["Turns"])

turns = float(dialog.input_value(translation["Turns"], 5))
if turns <= 0:
  exit()

width, height = image.get_size()
# Archimedean spiral: the distance between two turns is constant
max_radius = min(width, height) / 2 * 0.95
center = (width / 2, height / 2)
steps = int(turns * 120)
points = []
for i in range(steps + 1):
  t = i / steps
  angle = t * turns * 2 * math.pi
  r = t * max_radius
  points.append((center[0] + r * math.cos(angle), center[1] + r * math.sin(angle)))

image.do_begin()
layer.new()
layer.set_name(dialog.get_script_name())
tools.choose(tools.PEN)
tools.mouse(points)
image.do_end()
