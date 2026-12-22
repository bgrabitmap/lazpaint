# Layer effect > Bevel
# (fr) Effet de calque > Biseau
# (es) Efectos de capa > Bisel
# (de) Ebeneneffekte > Abgeflachte Kante
from lazpaint import image, layer, filters, dialog, selection

translation = dialog.translate_dict(["Layer is empty", "Size"])

if layer.is_empty():
    dialog.show_message(translation["Layer is empty"])
    exit()

size = dialog.input_value(translation["Size"] + " (px)", 8)
if size <= 0:
    exit()

FRIENDLY_NAME = dialog.get_script_name()
source_layer_id = layer.get_id()
source_layer_name = layer.get_name()

image.do_begin()
selection.deselect()

# relief layer: neutral gray whose transparency is softened near the borders
layer.duplicate()
relief_layer_id = layer.get_id()
layer.set_name(FRIENDLY_NAME + " - " + source_layer_name)
filters.filter_function(red=0.5, green=0.5, blue=0.5, gamma_correction=False)
filters.blur(radius=size)

# keep the relief only inside the shape of the source layer
layer.select_id(source_layer_id)
layer.duplicate()
filters.filter_function(red=1, green=1, blue=1, gamma_correction=False)
mask_index = image.get_layer_index()
relief_index = image.get_layer_index(relief_layer_id)
image.move_layer_index(mask_index, relief_index + 1)
layer.set_blend_op(layer.BLEND_MASK)
layer.merge_over()

# light the relief, with the dialog to adjust the light
layer.select_id(relief_layer_id)
layer.set_blend_op(layer.BLEND_HARD_LIGHT)
filters.phong(color_source=filters.PHONG_COLOR_LAYER, altitude_source=filters.PHONG_ALTITUDE_ALPHA_CHANNEL,
    altitude_percent=size * 2, validate=False)
image.do_end()
