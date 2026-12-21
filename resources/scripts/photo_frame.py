# Photo > Frame
# (fr) Photo > Cadre
# (es) Foto > Marco
# (de) Foto > Rahmen
from lazpaint import image, layer, tools, dialog

translation = dialog.translate_dict(["Border width"])

border = int(dialog.input_value(translation["Border width"] + " (px)", 20))
if border < 1:
  exit()

width, height = image.get_size()
# layer ids may change when the canvas is resized, so use the index
current_layer_index = image.get_layer_index()

# enlarge the canvas and put a layer of the back color under the others
image.do_begin()
image.canvas_size(width + 2 * border, height + 2 * border)
layer.new()
layer.set_name(dialog.get_script_name())
layer.fill(tools.get_back_color())
image.move_layer_index(image.get_layer_index(), 1)
image.select_layer_index(current_layer_index + 1)
image.do_end()
