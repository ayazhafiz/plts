"""Chapter 4E–H. Run ./mlc/run runtime 4E from the repo root."""


def decode(images, labels):
    """Two decompressed IDX files -> (pixel bytes, label bytes, pixels per image)."""
    raise NotImplementedError('4E: decode')


def batch(data, start, size, classes):
    """Return flat lists X (normalized pixels), Y (one-hot targets)."""
    raise NotImplementedError('4F: batch')


def epoch(data, starts, size, classes, current, spare, step, *, update):
    """Return (current, spare, (mean loss, accuracy fraction)) after all starts."""
    raise NotImplementedError('4G: epoch')


def fit(data, split, size, classes, current, spare, step):
    """Return three metric pairs: validation before, one training epoch, validation after."""
    raise NotImplementedError('4H: fit')
