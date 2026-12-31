# Render > Rectangular grid
# (fr) Rendu > Grille rectangulaire
# (es) Renderizar > Cuadrícula rectangular
# (de) Rendering > Rechteckiges Raster
from lazpaint import tools, image, layer, dialog, filters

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

translation = dialog.translate_dict(["Cell width", "Cell height"])

cell_width = int(dialog.input_value(translation["Cell width"] + " (px)", 32))
cell_height = int(dialog.input_value(translation["Cell height"] + " (px)", cell_width))
if cell_width < 1 or cell_height < 1:
  exit()

pen_width = tools.get_pen_width()
# odd pen widths are sharp on pixel centers, even ones between pixels
offset = 0.5 if round(pen_width) % 2 == 0 else 0

vertical = coverage("abs" + nearest("%s-%s" % (PX, num(offset)), cell_width), pen_width)
horizontal = coverage("abs" + nearest("%s-%s" % (PY, num(offset)), cell_height), pen_width)

image.do_begin()
layer.new(dialog.get_script_name())
draw_with_pen_color("max(%s,%s)" % (vertical, horizontal))
image.do_end()
