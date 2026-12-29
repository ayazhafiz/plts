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


def batch(
    data: tuple[bytes, bytes, int], start: int, size: int, classes: int
) -> tuple[list[float], list[float]]:
    """Return flat lists X (normalized pixels), Y (one-hot targets)."""
    images, labels, pixels = data
    stop = start + size
    if start < 0 or size <= 0 or stop > len(labels):
        raise ValueError("Batch outside dataset")

    x = [pixel / 255 for pixel in images[start * pixels : stop * pixels]]
    y = [0.0] * (size * classes)
    for i, label in enumerate(labels[start:stop]):
        if label >= classes:
            raise ValueError(f"Label {label} at image {start + i} outside class range")
        y[i * classes + label] = 1.0
    return x, y


def epoch(data, starts, size, classes, current, spare, step, *, update):
    """Return (current, spare, (mean loss, accuracy fraction)) after all starts."""
    _, labels, _ = data
    total_loss = 0.0
    correct = 0
    for start in starts:
        x, y = batch(data, start, size, classes)
        loss, scores = step(x, y, current, spare)
        total_loss += loss
        for i, label in enumerate(labels[start : start + size]):
            row = scores[i * classes : (i + 1) * classes]
            correct += row.index(max(row)) == label
        if update:
            current, spare = spare, current

    count = len(starts)
    return current, spare, (total_loss / count, correct / (count * size))


def fit(data, split, size, classes, current, spare, step):
    """Return three metric pairs: validation before, one training epoch, validation after."""
    count = len(data[1])
    if not 0 < split < count or size <= 0 or split % size or (count - split) % size:
        raise ValueError("Training and validation each need full, nonempty batches")

    train = range(0, split, size)
    validation = range(split, count, size)
    history = []
    for starts, update in [(validation, False), (train, True), (validation, False)]:
        current, spare, metrics = epoch(
            data, starts, size, classes, current, spare, step, update=update
        )
        history.append(metrics)
    return history
