# Guides > Golden ratio
# (fr) Repères > Nombre d'or
# (es) Guías > Proporción áurea
# (de) Hilfslinien > Goldener Schnitt
from lazpaint import tools, image, layer, dialog
import math

# The lines are shapes of a vector layer, so they can be edited afterwards.
def draw_lines(lines):
  previous_options = tools.get_shape_options()
  tools.choose(tools.POLYGON)
  tools.set_shape_options([tools.SHAPE_OPTION_DRAW_SHAPE])
  for points in lines:
    for point in points:
      tools.mouse(point)
    tools.keys("Return")
  tools.choose(tools.HAND)
  tools.set_shape_options(previous_options)

# odd pen widths are sharp on pixel centers, even ones between pixels
offset = 0.5 if round(tools.get_pen_width()) % 2 == 0 else 0
def at_pixel(value):
  return round(value) + offset

width, height = image.get_size()
PHI = (1 + math.sqrt(5)) / 2
lines = []
for fraction in (1 - 1/PHI, 1/PHI):
  x = at_pixel((width - 1) * fraction)
  y = at_pixel((height - 1) * fraction)
  lines.append([(x, 0), (x, height - 1)])
  lines.append([(0, y), (width - 1, y)])
# diagonal and the perpendiculars to it from the two other corners (golden triangles)
W, H = width - 1, height - 1
lines.append([(0, H), (W, 0)])
for corner, t in (((0, 0), H * H / (W * W + H * H)), ((W, H), W * W / (W * W + H * H))):
  lines.append([corner, (t * W, H - t * H)])

image.do_begin()
layer.new(dialog.get_script_name(), vectorial=True)
draw_lines(lines)
image.do_end()
