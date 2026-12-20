# Image links, HTML and layer scripting

The File menu action **Import layer from link or HTML...** is next to the file
import action. It accepts a direct HTTP(S) image URL, a base64 `data:` image URL,
or pasted HTML. For HTML it uses the first `<img src>`; quoted and unquoted
sources, entities, `<base href>` and the `SourceURL` header of Windows CF_HTML
are supported. Relative sources need an origin. Script/style contents and HTML
comments are ignored. It does not browse arbitrary web pages or run HTML code.

Paste from the HTML clipboard format shares this extraction and loading code.
HTTPS is preserved, rather than replaced with HTTP as in the old clipboard path.

Python scripts use the existing trusted LazPaint bindings, without `pathlib`,
`tempfile` or HTTP imports:

```python
from lazpaint import layer
ids = layer.add_from_link('<img src="https://example.org/image.png">')
# Direct URL convenience alias:
ids = layer.add_from_url('https://example.org/image.png')
```

The result is a list of layer GUIDs, as for `layer.add_from_file`. The insertion
and GUID registration form one undo group for scripting. Existing file-import
fitting, selection and layer ownership rules apply. Processing happens in memory;
no temporary image is written. Errors propagate through the normal scripting
error handler. These commands perform network requests on behalf of the script;
this is not a general-purpose Python sandbox.

The download limit is `4 * MaxImageWidth * MaxImageHeight + 1 MiB`: currently
257 MiB, allowing an uncompressed 8192 x 8192 32-bit BMP plus its header. The
encoded-file limit is separate from the 8192 x 8192 dimension limit. Dimensions
are inspected before pixel decoding and checked again afterwards. This is not a
limit on total process memory, and some valid larger encoded high-bit-depth
files may exceed the transfer limit. Credentials in URLs, non-HTTP redirects and
HTTPS-to-HTTP redirects are rejected. Redirects are limited to five, the native
Cocoa download has a 30-second deadline, and the FPHTTP path also has connection,
I/O and stream-write deadlines. Native Cocoa streams incoming chunks instead of
accumulating the entire response as NSData. Existing unlimited updater calls keep
their previous behavior.

## Automated transport/parser checks

Requires Lazarus/FPC, the normal LazPaint package links (BGRABitmapPack,
BGRAControls, lazpaintcontrols, LCL), and Python 3 for the local fixture server.
An isolated Lazarus profile can be selected with `--pcp=/path/to/profile`.

```sh
lazbuild --ws=cocoa test_link.lpi
python3 run_http_test.py ./test_link
```

Choose the installed widgetset on other platforms. If macOS blocks an executable
loaded from Documents, copy the executable to a writable local cache directory
before running it. Results are printed and saved in `link-result.txt` alongside
`Application.ExeName`; the executable exits nonzero on failure.

The fixture server binds only to 127.0.0.1, chooses a free port, and shuts down
when the test ends. No third-party service or credentials are required. The 27
checks cover source parsing, actual PNG decoding, data URLs, redirects, HTTP
errors, a malformed/non-image response, dimensions exceeding the limit, and
known/unknown response-length byte limits. Small custom byte limits avoid
allocating a 257 MiB test download.

On Cocoa, the same tests can exercise the FPHTTP backend used on other platforms:

```sh
lazbuild --ws=cocoa --build-mode=FPHTTP test_link.lpi
python3 run_http_test.py ./test_link_fphttp
```

That build defines `LAZPAINT_USE_FPHTTPCLIENT` and uses a separate unit directory.
It is a backend test on macOS, not a native Windows/Linux validation. Local HTTP
fixtures do not test production HTTPS certificate chains or all supported image
formats.

## Application scripting and native UI

`check_layer.py` exercises HTML/data imports through the real application Python
bridge, returned GUIDs, and single-step undo. Run it in an image, or use command
line input/script/output arguments with a disposable input image. Script checking
must remain enabled. No provider service is involved.

Also verify the actual menu placement, a multiline paste, OK/Cancel and empty or
invalid input. Check one added layer on success, unchanged document on errors or
Cancel, and one undo operation removing the imported layer. Close test instances
when finished.
