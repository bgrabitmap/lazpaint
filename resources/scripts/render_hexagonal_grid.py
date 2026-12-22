# Render > Hexagonal grid
# (fr) Rendu > Grille hexagonale
# (es) Renderizar > Cuadrícula hexagonal
# (de) Rendering > Sechseckiges Raster
from lazpaint import tools, image, layer, dialog, filters
import math

# The pattern is computed for each pixel with the Function filter, in one
# step whatever the number of lines.
PX = "round(x*width)"
PY = "round(y*height)"

def num(value):
  return repr(float(value))

def coverage(distance, line_width):
  # antialiased coverage of a line of the given width at this distance
  return "max(0.0,min(1.0,%s-(%s)))" % (num(line_width / 2 + 0.5), distance)

def nearest(value, step):
  # signed distance from value to the nearest multiple of step
  return "((%s)-%s*round((%s)/%s))" % (value, num(step), value, num(step))

def draw_with_pen_color(alpha):
  pen = tools.get_fore_color()
  filters.filter_function(red=num(pen.red / 255), green=num(pen.green / 255), blue=num(pen.blue / 255),
                          alpha="(%s)*%s" % (alpha, num(pen.alpha / 255)), gamma_correction=False)

translation = dialog.translate_dict(["Hexagon size"])

radius = float(dialog.input_value(translation["Hexagon size"] + " (px)", 30))
if radius < 2:
  exit()

pen_width = tools.get_pen_width()
# Hexagons with a vertex at the top. Their centers form two rectangular
# lattices of step (sqrt(3)*radius, 3*radius), the second one shifted by half
# a step. The hexagon containing a pixel is the one of the nearest center.
step_x = math.sqrt(3) * radius
step_y = 3 * radius
apothem = math.sqrt(3) / 2 * radius

def hex_norm(shift_x, shift_y):
  # distance from the nearest center of the lattice, measured across the sides
  dx = "abs%s" % nearest("%s-%s" % (PX, num(shift_x)), step_x)
  dy = "abs%s" % nearest("%s-%s" % (PY, num(shift_y)), step_y)
  return "max(%s,%s*0.5+%s*%s)" % (dx, dx, dy, num(math.sqrt(3) / 2))

inside = "min(%s,%s)" % (hex_norm(0, 0), hex_norm(step_x / 2, step_y / 2))

image.do_begin()
layer.new(dialog.get_script_name())
draw_with_pen_color(coverage("%s-%s" % (num(apothem), inside), pen_width))
image.do_end()
