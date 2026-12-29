"""Offline, tiny MNIST fixtures. No compiler, downloads or random weights."""

import struct
import unittest

from training import batch, decode, epoch, fit


class Lab4E(unittest.TestCase):
    images = struct.pack('>4I', 2051, 2, 2, 3) + bytes(range(12))
    labels = struct.pack('>2I', 2049, 2) + bytes([9, 0])

    def test_rectangular_images_preserve_file_order(self):
        self.assertEqual(decode(self.images, self.labels), (bytes(range(12)), bytes([9, 0]), 6))

    def test_reject_malformed_files(self):
        for reason, images, labels in [
            ('image magic', b'BAD!' + self.images[4:], self.labels),
            ('label magic', self.images, b'BAD!' + self.labels[4:]),
            ('different counts', self.images, struct.pack('>2IB', 2049, 1, 9)),
            ('short header', self.images[:8], self.labels),
            ('missing pixel', self.images[:-1], self.labels),
            ('extra label', self.images, self.labels + b'!'),
        ]:
            with self.subTest(reason), self.assertRaises(ValueError):
                decode(images, labels)


class Lab4F(unittest.TestCase):
    data = bytes([13, 17, 255, 0, 51, 204]), bytes([1, 2, 0]), 2

    def test_last_full_batch_aligns_images_and_labels(self):
        x, y = batch(self.data, 1, 2, 3)
        self.assertEqual(x, [1., 0., .2, .8])
        self.assertEqual(y, [0, 0, 1, 1, 0, 0])

    def test_reject_bad_ranges_and_class(self):
        for start, size, classes in [(-1, 1, 3), (2, 2, 3), (1, 1, 2)]:
            with self.subTest(start=start, size=size, classes=classes), self.assertRaises(ValueError):
                batch(self.data, start, size, classes)


class Lab4G(unittest.TestCase):
    data = bytes([0, 51, 102, 153]), bytes([0, 1, 1, 1]), 1

    @staticmethod
    def step(x, y, current, dest):
        dest[0] = current[0] + 2
        return current[0], [-1, -1, -3, -2]

    def test_training_uses_each_update_and_scores_before_swap(self):
        a, b = [1], [99]
        current, spare, metrics = epoch(self.data, [2, 0, 2], 2, 2, a, b, self.step, update=True)
        self.assertIs(current, b)
        self.assertIs(spare, a)
        self.assertEqual(current, [7])
        self.assertEqual(metrics, (3, 4 / 6))

    def test_validation_never_adopts_an_update_even_between_batches(self):
        a, b = [1], [99]
        current, spare, metrics = epoch(self.data, [0, 2], 2, 2, a, b, self.step, update=False)
        self.assertIs(current, a)
        self.assertIs(spare, b)
        self.assertEqual(current, [1])
        self.assertEqual(metrics, (1, .75))


class Lab4H(unittest.TestCase):
    def test_odd_training_count_and_disjoint_validation(self):
        data = bytes(range(10)), bytes([0] * 10), 1
        trace = []

        def step(x, y, current, dest):
            trace.append((round(x[0] * 255), current[0]))
            dest[0] = current[0] + 1
            return current[0], [1, 0, 1, 0]

        history = fit(data, 6, 2, 2, [0], [-1], step)
        self.assertEqual(trace, [(6, 0), (8, 0), (0, 0), (2, 1), (4, 2), (6, 3), (8, 3)])
        self.assertEqual(list(history), [(0, 1), (1, 1), (3, 1)])

    def test_reject_partial_or_empty_splits_before_first_step(self):
        for n, split in [(7, 3), (7, 4), (8, 0), (8, 8)]:
            with self.subTest(n=n, split=split), self.assertRaises(ValueError):
                fit((bytes(n), bytes(n), 1), split, 2, 2, [0], [0], self.fail)
