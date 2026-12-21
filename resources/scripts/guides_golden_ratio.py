# Guides > Golden ratio
# (fr) Repères > Nombre d'or
# (es) Guías > Proporción áurea
# (de) Hilfslinien > Goldener Schnitt
from lazpaint import tools, image, layer, dialog
import math

width, height = image.get_size()
PHI = (1 + math.sqrt(5)) / 2

image.do_begin()
layer.new()
layer.set_name(dialog.get_script_name())
tools.choose(tools.PEN)
for fraction in (1 - 1/PHI, 1/PHI):
  x = round((width - 1) * fraction)
  y = round((height - 1) * fraction)
  tools.mouse([(x, 0), (x, height - 1)])
  tools.mouse([(0, y), (width - 1, y)])
# diagonal and the perpendiculars to it from the two other corners (golden triangles)
W, H = width - 1, height - 1
tools.mouse([(0, H), (W, 0)])
for corner, t in (((0, 0), H * H / (W * W + H * H)), ((W, H), W * W / (W * W + H * H))):
  tools.mouse([corner, (t * W, H - t * H)])
image.do_end()
