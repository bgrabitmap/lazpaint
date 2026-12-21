# Render > Rectangular grid
# (fr) Rendu > Grille rectangulaire
# (es) Renderizar > Cuadrícula rectangular
# (de) Rendering > Rechteckiges Raster
from lazpaint import tools, image, layer, dialog

translation = dialog.translate_dict(["Cell width", "Cell height"])

cell_width = int(dialog.input_value(translation["Cell width"] + " (px)", 32))
cell_height = int(dialog.input_value(translation["Cell height"] + " (px)", cell_width))
if cell_width < 1 or cell_height < 1:
  exit()

width, height = image.get_size()
# odd pen widths are sharp on pixel centers, even ones between pixels
offset = 0.5 if round(tools.get_pen_width()) % 2 == 0 else 0

image.do_begin()
layer.new()
layer.set_name(dialog.get_script_name())
tools.choose(tools.PEN)
for x in range(0, width, cell_width):
  tools.mouse([(x + offset, offset), (x + offset, height - 1 + offset)])
for y in range(0, height, cell_height):
  tools.mouse([(offset, y + offset), (width - 1 + offset, y + offset)])
image.do_end()
