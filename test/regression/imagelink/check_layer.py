# Test > Linked image
from lazpaint import image, layer
before = image.get_all_layers_id()
link = "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAIAAAACCAYAAABytg0kAAAAEUlEQVR4nGP4z8DwH4QZYAwAR8oH+WdZbrcAAAAASUVORK5CYII="
ids = layer.add_from_link('<img src="' + link + '">')
assert isinstance(ids, list) and len(ids) == 1
assert len(image.get_all_layers_id()) == len(before) + 1
assert ids[0] == layer.get_id()
image.undo()
assert image.get_all_layers_id() == before
ids = layer.add_from_url(link)
assert isinstance(ids, list) and len(ids) == 1
assert len(image.get_all_layers_id()) == len(before) + 1
image.undo()
assert image.get_all_layers_id() == before
print("LINK_SCRIPT_PASS: HTML, data URL, GUIDs and undo")
