# Render > Isometric grid
# (fr) Rendu > Grille isométrique
# (es) Renderizar > Cuadrícula isométrica
# (de) Rendering > Isometrisches Raster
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

translation = dialog.translate_dict(["Cell width"])

cell_width = float(dialog.input_value(translation["Cell width"] + " (px)", 40))
if cell_width < 2:
  exit()

pen_width = tools.get_pen_width()
# Equilateral triangles: vertical lines every cell_width pixels, and lines at
# +30° and -30° crossing them on the same points.
slope = math.tan(math.radians(30))
step_y = 2 * cell_width * slope  # vertical distance between two parallel slanted lines
cos30 = math.cos(math.radians(30))

vertical = coverage("abs" + nearest(PX, cell_width), pen_width)
def slanted(sign):
  # vertical distance to the nearest line, times cos 30° for the distance across it
  t = "%s%s%s*%s" % (PY, sign, PX, num(slope))
  return coverage("abs%s*%s" % (nearest(t, step_y), num(cos30)), pen_width)

image.do_begin()
layer.new(dialog.get_script_name())
draw_with_pen_color("max(%s,max(%s,%s))" % (vertical, slanted("-"), slanted("+")))
image.do_end()
