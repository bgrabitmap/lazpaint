# Layer > Import PixelDojo or PixelRouter image
# SPDX-License-Identifier: MIT
# Paste a finished image link. Only that link is fetched. No keys are needed.
from pathlib import Path
from tempfile import TemporaryDirectory

from lazpaint import dialog, layer
import json
from http.client import HTTPSConnection, HTTPException
from urllib.parse import urlsplit

HOSTS = {"pixelrouter.ai", "pixeldojo.ai", "cdn.pixeldojo.ai", "temp.pixeldojo.ai"}
LIMIT = 32 * 1024 * 1024


def image_url(raw):
    """Accept a direct output URL or either provider's completed receipt."""
    invalid = (
        "Use a completed image result or a direct PixelDojo or PixelRouter image link."
    )
    if not isinstance(raw, str) or len(raw) > 131072:
        raise ValueError(invalid)
    url = raw.strip()
    if url.startswith("{"):
        try:
            job = json.loads(url)
            if job.get("status") != "completed" or job.get("type", "image") != "image":
                raise ValueError(invalid)
            result = job["output"]
            if isinstance(result, dict):
                images = result.get("images")
                if not isinstance(images, list) or not images:
                    raise ValueError(invalid)
                url = images[0]
            else:
                url = result
        except (ValueError, KeyError, RecursionError):
            raise ValueError(invalid) from None
    if (
        not isinstance(url, str)
        or not url.isascii()
        or len(url) > 8192
        or any(ord(c) <= 32 or ord(c) == 127 or c in "#\\" for c in url)
    ):
        raise ValueError(invalid)
    if url.startswith("/media/"):
        url = "https://pixelrouter.ai" + url
    parts = urlsplit(url)
    if (
        parts.scheme != "https"
        or parts.netloc not in HOSTS
        or parts.path in ("", "/")
        or parts.path.startswith(("//", "/api/", "/v1/", "/dashboard"))
    ):
        raise ValueError(invalid)
    return parts


def fetch_image(raw):
    """Return (file suffix, bytes). No redirects, ambient cookies or credentials."""
    parts = image_url(raw)
    conn = HTTPSConnection(parts.netloc, timeout=12)
    failed = "Cannot download image. Check the link or download it manually."
    try:
        conn.request("GET", parts.path + ("?" + parts.query if parts.query else ""))
        response = conn.getresponse()
        if response.status != 200:
            raise ValueError(failed)
        data = response.read(LIMIT + 1)
    except (HTTPException, OSError):
        raise ValueError(failed) from None
    finally:
        conn.close()
    if len(data) > LIMIT:
        raise ValueError("Image exceeds 32 MiB.")
    if data.startswith(b"\x89PNG\r\n\x1a\n"):
        return ".png", data
    if data.startswith(b"\xff\xd8\xff"):
        return ".jpg", data
    if data.startswith(b"RIFF") and data[8:12] == b"WEBP":
        return ".webp", data
    raise ValueError("Expected a PNG, JPEG or WebP image.")


def main():
    link = dialog.input_text("PixelDojo or PixelRouter image URL (no API keys):")
    if not link:
        return
    try:
        suffix, data = fetch_image(link)
        with TemporaryDirectory() as folder:
            path = Path(folder) / ("result" + suffix)
            path.write_bytes(data)
            if not layer.add_from_file(str(path)):
                dialog.show_message("LazPaint could not load this image as a layer.")
    except ValueError as error:
        dialog.show_message(str(error))
    except OSError:
        dialog.show_message("Could not create the temporary image.")


if __name__ == "__main__":
    main()
