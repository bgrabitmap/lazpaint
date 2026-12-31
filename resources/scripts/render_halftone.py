# Render > Halftone
# (fr) Rendu > Trame de points
# (es) Renderizar > Semitono
# (de) Rendering > Rasterpunkte
from lazpaint import tools, image, layer, dialog, filters

translation = dialog.translate_dict(["Dot spacing"])

spacing = int(dialog.input_value(translation["Dot spacing"] + " (px)", 8))
if spacing < 2:
  exit()

CHANNELS = ["red", "green", "blue", "alpha"]

def num(value):
  return repr(float(value))

width, height = image.get_size()
# The Pixelate filter gives the average color of each cell. Its grid is
# centered on the image: compute where the first cell starts.
def first_cell(size):
  remainder = size % spacing
  return 0 if remainder == 0 else -((spacing - remainder) // 2)

def from_cell_center(pos, origin):
  return "(frac((round(%s)-%s)/%s)*%s-%s)" % (pos, num(origin), num(spacing), num(spacing), num((spacing - 1) / 2))

dx = from_cell_center("x*width", first_cell(width))
dy = from_cell_center("y*height", first_cell(height))
distance = "sqrt(%s^2+%s^2)" % (dx, dy)
# disc area proportional to darkness: at full darkness, discs touch diagonally;
# transparent areas are considered as light
darkness = "max(0.0,1.0-L)*alpha"
radius = "%s*sqrt(%s)" % (num(spacing * 0.7071), darkness)
dot = "max(0.0,min(min(1.0,2*%s),%s-%s+0.5))" % (radius, radius, distance)

pen = tools.get_fore_color()
back = tools.get_back_color()
def mix(channel):
  b = back[CHANNELS.index(channel)] / 255
  p = pen[CHANNELS.index(channel)] / 255
  return "%s+%s*%s" % (num(b), num(p - b), dot)

image.do_begin()
layer.duplicate()
layer.set_name(dialog.get_script_name())
filters.pixelate(spacing, filters.PIXELATE_QUALITY_LINEAR)
filters.filter_function(red=mix("red"), green=mix("green"), blue=mix("blue"), alpha="1.0", gamma_correction=False)
image.do_end()
