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
# Archimedean spiral: the distance between two turns is constant.
# It is a curve of a vector layer going through 16 points per turn,
# so that it can be edited afterwards.
max_radius = min(width, height) / 2 * 0.95
center = ((width - 1) / 2, (height - 1) / 2)
steps = max(2, math.ceil(turns * 16))
points = []
for i in range(steps + 1):
  t = i / steps
  angle = t * turns * 2 * math.pi
  r = t * max_radius
  points.append((center[0] + r * math.cos(angle), center[1] + r * math.sin(angle)))

previous_options = tools.get_shape_options()
previous_style = tools.get_spline_style()
image.do_begin()
layer.new(dialog.get_script_name(), vectorial=True)
tools.choose(tools.SPLINE)
tools.set_shape_options([tools.SHAPE_OPTION_DRAW_SHAPE])
tools.set_spline_style(tools.SPLINE_STYLE_CROSSING)
for point in points:
  tools.mouse(point)
tools.keys("Return")
tools.choose(tools.HAND)
tools.set_shape_options(previous_options)
tools.set_spline_style(previous_style)
image.do_end()
