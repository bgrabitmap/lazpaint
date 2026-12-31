# Layer effect > Outer glow
# (fr) Effet de calque > Lueur externe
# (es) Efectos de capa > Resplandor exterior
# (de) Ebeneneffekte > Schein nach außen
from lazpaint import dialog

try:
    from tkinter import Tk, Frame, Label, Scale, HORIZONTAL, Button, RIGHT, W, E
except ImportError:
    dialog.show_message("Please install tkinter. On Debian distributions, use the command: apt install python3-tk")
    exit()

from lazpaint import colors, image, layer, filters, selection

translation = dialog.translate_dict(["Layer is empty", "Radius", "Opacity", "Color", "OK", "Cancel",
    "Run this script again to update effect"])

if layer.is_empty():
    dialog.show_message(translation["Layer is empty"])
    exit()

############ image processing

FRIENDLY_NAME = dialog.get_script_name()
MAX_RADIUS = 100
MAX_OPACITY = 255

# when run on the glow layer, work on its source layer
source_layer_id = layer.get_registry("glow-source-layer-id")
if source_layer_id is not None and image.get_layer_index(source_layer_id) is not None:
    layer.select_id(source_layer_id)
else:
    source_layer_id = layer.get_id()
source_layer_name = layer.get_name()

chosen_radius = layer.get_registry("glow-radius")
if chosen_radius is None:
    chosen_radius = image.get_registry("glow-radius")
if chosen_radius is None:
    chosen_radius = 10

glow_layer_id = layer.get_registry("glow-layer-id")
if glow_layer_id is not None and image.get_layer_index(glow_layer_id) is None:
    glow_layer_id = None

glow_color = None
if glow_layer_id is not None:
    layer.select_id(glow_layer_id)
    chosen_opacity = layer.get_opacity()
    glow_color = colors.str_to_RGBA(layer.get_registry("glow-color"))
    layer.select_id(source_layer_id)
else:
    chosen_opacity = 255
if glow_color is None:
    glow_color = colors.str_to_RGBA(image.get_registry("glow-color"))
if glow_color is None:
    glow_color = colors.RGB(255, 255, 160)

def create_glow_layer():
    global glow_layer_id
    image.do_begin()
    if glow_layer_id is not None:
        layer.select_id(glow_layer_id)
        layer.remove()
    layer.select_id(source_layer_id)
    layer.duplicate()
    layer.set_name(FRIENDLY_NAME + " - " + source_layer_name)
    layer.set_registry("glow-source-layer-id", source_layer_id)
    glow_layer_id = layer.get_id()
    glow_index = image.get_layer_index()
    image.move_layer_index(glow_index, glow_index-1)
    filters.filter_function(red=glow_color.red/255, green=glow_color.green/255, blue=glow_color.blue/255, gamma_correction=False)
    layer.set_registry("glow-color", glow_color)
    layer.set_opacity(chosen_opacity)
    image.do_end()

blur_done = False

def apply_blur():
    global blur_done
    if blur_done:
        image.undo()
        blur_done = False
    image.do_begin()
    # blur twice the alpha so that the glow is visible around the shape
    filters.blur(radius=chosen_radius)
    filters.filter_function(alpha="min(alpha*2,1)", gamma_correction=False)
    layer.set_opacity(chosen_opacity)
    blur_done = image.do_end()

######## interface

def button_ok_click():
    layer.select_id(source_layer_id)
    layer.set_registry("glow-radius", chosen_radius)
    layer.set_registry("glow-layer-id", glow_layer_id)
    image.set_registry("glow-radius", chosen_radius)
    image.set_registry("glow-color", glow_color)
    image.do_end()
    exit()

def button_cancel_click():
    if image.do_end():
        image.undo()
    layer.select_id(source_layer_id)
    exit()

def button_color_click():
    global glow_color, blur_done
    new_color = colors.show_dialog(glow_color)
    if new_color is not None and new_color != glow_color:
        glow_color = new_color
        create_glow_layer()
        blur_done = False
        apply_blur()

scale_radius_update_job = None

def scale_radius_update_do():
    global scale_radius_update_job, chosen_radius
    new_radius = scale_radius.get()
    if new_radius != chosen_radius:
        chosen_radius = new_radius
        apply_blur()
    scale_radius_update_job = None

def scale_radius_update(event):
    global scale_radius_update_job
    if scale_radius_update_job:
        window.after_cancel(scale_radius_update_job)
    scale_radius_update_job = window.after(500, scale_radius_update_do)

scale_opacity_update_job = None

def scale_opacity_update_do():
    global scale_opacity_update_job, chosen_opacity
    new_opacity = scale_opacity.get()
    if new_opacity != chosen_opacity:
        chosen_opacity = new_opacity
        layer.select_id(glow_layer_id)
        layer.set_opacity(chosen_opacity)
    scale_opacity_update_job = None

def scale_opacity_update(event):
    global scale_opacity_update_job
    if scale_opacity_update_job:
        window.after_cancel(scale_opacity_update_job)
    scale_opacity_update_job = window.after(100, scale_opacity_update_do)

window = Tk()
window.title(FRIENDLY_NAME)
window.resizable(False, False)

frame = Frame(window)
frame.pack()

label_radius = Label(frame, text=translation["Radius"])
label_radius.grid(column=0, row=0)
scale_radius = Scale(frame, from_=0, to=MAX_RADIUS, orient=HORIZONTAL, command=scale_radius_update)
scale_radius.grid(column=1, row=0, sticky=W+E, padx=10)
scale_radius.set(chosen_radius)

label_opacity = Label(frame, text=translation["Opacity"])
label_opacity.grid(column=0, row=1)
scale_opacity = Scale(frame, from_=0, to=MAX_OPACITY, orient=HORIZONTAL, command=scale_opacity_update)
scale_opacity.grid(column=1, row=1, sticky=W+E, padx=10)
scale_opacity.set(chosen_opacity)

button_color = Button(frame, text=translation["Color"], command=button_color_click)
button_color.grid(column=1, row=2, sticky=W, padx=10)

label_info = Label(frame, text=translation["Run this script again to update effect"],
    background="lemon chiffon", foreground="black", borderwidth=1, relief="solid")
label_info.grid(column=0, row=3, columnspan=2)

frame.columnconfigure(0, pad=20)
frame.columnconfigure(1, minsize=250)
for row in range(3):
    frame.rowconfigure(row, pad=20)

button_ok = Button(window, text=translation["OK"], command=button_ok_click)
button_ok.pack(side=RIGHT, padx=10, pady=10)
button_cancel = Button(window, text=translation["Cancel"], command=button_cancel_click)
button_cancel.pack(side=RIGHT, pady=10)

image.do_begin()
selection.deselect()
create_glow_layer()
apply_blur()

window.update()
window_width = window.winfo_width()
screen_width = window.winfo_screenwidth()
window.geometry('+%d+0' % (int((screen_width - window_width) / 2)))

window.lift()
window.attributes('-topmost', True)
window.after_idle(window.attributes, '-topmost', False)

window.mainloop()
button_cancel_click()
