"""Chapter 4E–H. Run ./mlc/run runtime 4E from the repo root."""

import struct


def decode(images: bytes, labels: bytes) -> tuple[bytes, bytes, int]:
    """Two decompressed IDX files -> (pixel bytes, label bytes, pixels per image)."""
    if len(images) < 16 or len(labels) < 8:
        raise ValueError("Truncated IDX header")

    magic, count, rows, cols = struct.unpack_from(">4I", images)
    label_magic, label_count = struct.unpack_from(">2I", labels)

    if magic != 2051 or label_magic != 2049:
        raise ValueError("Invalid IDX magic")
    if count != label_count:
        raise ValueError("Image and label counts differ")

    pixels = rows * cols
    images, labels = images[16:], labels[8:]

    if len(images) != count * pixels or len(labels) != count:
        raise ValueError("Invalid IDX payload length")

    return images, labels, pixels


def batch(data, start, size, classes):
    """Return flat lists X (normalized pixels), Y (one-hot targets)."""
    raise NotImplementedError('4F: batch')


def epoch(data, starts, size, classes, current, spare, step, *, update):
    """Return (current, spare, (mean loss, accuracy fraction)) after all starts."""
    raise NotImplementedError('4G: epoch')


def fit(data, split, size, classes, current, spare, step):
    """Return three metric pairs: validation before, one training epoch, validation after."""
    raise NotImplementedError('4H: fit')
