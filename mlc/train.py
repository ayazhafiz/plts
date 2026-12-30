"""MNIST I/O and measurement. Only the compiled run function updates parameters."""

import ctypes as ct
import gzip
import hashlib
import math
import random
import re
import statistics
import subprocess
import tempfile
import time
import urllib.request
from pathlib import Path


def idx_files(cache, split):
    hashes = {
        'train': ('440fcabf73cc546fa21475e81ea370265605f56be210a4024d2ca8f203523609',
                  '3552534a0a558bbed6aed32b30c495cca23d567ec52cac8be1a0730e8010255c'),
        't10k': ('8d422c7b0a1c1c79245a5bcf07fe86e33eeafee792b84584aec276f5a2dbc4e6',
                 'f7ae60f92e00ec6debd23a6088c31dbd2371eca3ffa0defaefb259924204aec6'),
    }

    def read(name, digest):
        path = cache / f'{split}-{name}-ubyte.gz'
        if path.exists():
            data = path.read_bytes()
        else:
            url = f'https://storage.googleapis.com/cvdf-datasets/mnist/{path.name}'
            with urllib.request.urlopen(url, timeout=60) as response:
                data = response.read()
        if hashlib.sha256(data).hexdigest() != digest:
            raise SystemExit(f'MNIST checksum mismatch; remove {path} if cached and retry')
        if not path.exists():
            path.write_bytes(data)
        return gzip.decompress(data)

    images, labels = hashes[split]
    return read('images-idx3', images), read('labels-idx1', labels)


def dataset(cache, split):
    images, labels = idx_files(cache, split)
    return images[16:], labels[8:]


def generate(root, schedule):
    result = subprocess.run(['dune', 'exec', 'mlc/mnist.exe', '--', schedule], cwd=root,
                            check=False, stdout=subprocess.PIPE, text=True)
    if result.returncode:
        raise SystemExit(result.returncode)
    return result.stdout.split('\n', 1)


CC = ['cc', '-std=c99', '-O2', '-ffp-contract=off', '-fPIC', '-x', 'c', '-']


def native(code):
    with tempfile.TemporaryDirectory() as tmp:
        lib = Path(tmp) / 'model.so'
        subprocess.run([*CC, '-shared', '-o', lib], input=code, text=True, check=True)
        run = ct.CDLL(str(lib)).run
        run.argtypes = [ct.POINTER(ct.POINTER(ct.c_float))] * 2
        run.restype = None
        return run


def benchmark(schedule, base, selected, batch, inputs, outputs, buffers):
    # Warm both kernels on identical inputs. Don't let a missed store inherit base's result.
    base(inputs, outputs)
    expected = [bytes(buf) for buf in buffers]
    for buf in buffers:
        ct.memset(buf, 0xff, ct.sizeof(buf))
    selected(inputs, outputs)
    names = ('kernel output',) if len(buffers) == 1 else ('loss', 'scores', 'W', 'b', 'V', 'c')
    for name, buf, ref in zip(names, buffers, expected, strict=True):
        if bytes(buf) != ref:
            raise SystemExit(f'{schedule}: {name} differs from base')
    if not math.isfinite(buffers[0][0]):
        raise SystemExit('Nonfinite loss')

    runs = (base, selected)
    rates = ([], [])
    repeats = 10
    for trial in range(10):
        for i in ((0, 1) if trial % 2 == 0 else (1, 0)):
            run = runs[i]
            before = time.perf_counter()
            for _ in range(repeats):
                run(inputs, outputs)
            elapsed = time.perf_counter() - before
            rates[i].append(batch * repeats / elapsed)
    baseline, candidate = map(statistics.median, rates)
    return baseline, candidate


def reshape_bench(root):
    for layout in ('pixels', 'channels'):
        runs = []
        for policy, expected in [('copy', 2), ('symbolic', 1)]:
            command = ['dune', 'exec', 'mlc/mnist.exe', '--', 'reshape', layout, policy]
            result = subprocess.run(command, cwd=root, stdout=subprocess.PIPE, text=True, check=False)
            if result.returncode:
                raise SystemExit('Check the reshape implementation with mlc/run test 7B5 first.')
            header, code = result.stdout.split('\n', 1)
            size, kernels = map(int, header.split())
            print(f'{layout} / {policy}: {kernels} kernels\n{code}')
            if kernels != expected:
                raise SystemExit(f'{policy}: expected {expected} kernels before the output copy')
            runs.append(native(code))
        rng = random.Random(411)
        data = (ct.c_float * size)(*(rng.uniform(-1, 1) for _ in range(size)))
        output = (ct.c_float * size)()
        pointers = ct.POINTER(ct.c_float) * 1
        base, selected = benchmark(layout, runs[0], runs[1], size, pointers(data), pointers(output), [output])
        print(f'{layout}: identical outputs, median ns/element: copy={1e9/base:.3f} '
              f'symbolic={1e9/selected:.3f} speedup={selected/base:.2f}x')


def experiment(root, mode, full_step=None):
    # Keep each product's scratch inputs fixed across all of its candidates.
    rng = random.Random(411)
    command = ['dune', 'exec', 'mlc/mnist.exe', '--', mode]
    with subprocess.Popen(command, cwd=root, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                          text=True) as proc:
        assert proc.stdout and proc.stdin
        reference = None
        for line in proc.stdout:
            action, label = line.strip().split(' ', 1)
            if action in ('kernel', 'winner'):
                print(line.strip(), flush=True)
                continue
            label, length = label.rsplit(' ', 1)
            code = proc.stdout.read(int(length))
            if len(code) != int(length):
                raise SystemExit(f'Incomplete C source for {label}')
            if action == 'reference':
                count, *sizes = map(int, label.split())
                arrays = [(ct.c_float * n)(*(rng.uniform(-1, 1) for _ in range(n))) for n in sizes]
                inputs = (ct.POINTER(ct.c_float) * len(arrays))(*arrays)
                output = (ct.c_float * count)()
                outputs = (ct.POINTER(ct.c_float) * 1)(output)
                reference = native(code)
                continue
            if action == 'try' and reference is not None:
                _, rate = benchmark(label, reference, native(code), 1, inputs, outputs, [output])
                print(f'  {label:8} {1e6/rate:9.3f} µs/call  output matches', flush=True)
            elif action in ('composed', 'trial', 'recheck') and full_step is not None:
                rate = full_step(f'{action} {label}', code)
            else:
                raise SystemExit(f'Unexpected benchmark request: {line}')
            print(rate, file=proc.stdin, flush=True)
        if proc.wait():
            raise SystemExit(proc.returncode)


def main(root, mode, schedule='base', beam=None, *, cnn=False):
    if mode == 'outline':
        raise SystemExit(subprocess.call(['dune', 'exec', 'mlc/mnist.exe', '--', mode], cwd=root))
    if mode == 'kernels':
        return experiment(root, mode)
    cache = root / '_build' / 'mnist'
    cache.mkdir(parents=True, exist_ok=True)
    if mode == 'preview':
        images, labels = dataset(cache, 'train')
        for row in range(28):
            print('  '.join(''.join(' .:-=+*#%@'[images[i*784 + row*28 + j]*9//255]
                                    for j in range(28)) for i in range(3)))
        print('Labels:', *labels[:3])
        return

    target = 'base' if mode in ('compose', 'context') else schedule
    header, code = generate(root, 'cnn' if cnn else target)
    if mode == 'c':
        print(code, end='')
        return
    if mode == 'asm':
        subprocess.run([*CC, '-S', '-o', '-'], input=code, text=True, check=True)
        return
    batch, pixels, hidden, classes, rate, *layout = header.split()
    batch, pixels, hidden, classes = map(int, (batch, pixels, hidden, classes))
    if pixels != 784 or classes != 10 or 5000 % batch:
        raise SystemExit('Expected 784 pixels, 10 classes and complete batches')
    fan_in, features = map(int, layout) if cnn else (pixels, hidden)
    model = f'CNN: {hidden} filters → {features}' if cnn else f'v1: {pixels} → {hidden}'
    print(f'MNIST {model} → {classes}, batch={batch}, SGD={rate}, seed=411')
    print('Generated C:', hashlib.sha256(code.encode()).hexdigest()[:16], flush=True)
    run = native(code)
    rng = random.Random(411)

    def floats(n):
        return (ct.c_float * n)()

    def weights(rows, cols):
        limit = math.sqrt(6 / rows)
        values = floats(rows * cols)
        values[:] = [rng.uniform(-limit, limit) for _ in values]
        return values

    params = [weights(fan_in, hidden), floats(hidden), weights(features, classes), floats(classes)]
    spare = [floats(len(p)) for p in params]
    loss, scores = floats(1), floats(batch * classes)
    pointers = ct.POINTER(ct.c_float) * 6
    if mode == 'student':
        import training

        params, spare = tuple(params), tuple(spare)

        def step(x, y, current, dest):
            if not ((current is params and dest is spare) or (current is spare and dest is params)):
                raise ValueError('pass the two original parameter banks in distinct roles')
            if len(x) != batch * pixels or len(y) != batch * classes:
                raise ValueError('step needs one complete batch')
            inputs = pointers((ct.c_float * len(x))(*x), (ct.c_float * len(y))(*y), *current)
            run(inputs, pointers(loss, scores, *dest))
            if not math.isfinite(loss[0]):
                raise ValueError('nonfinite loss')
            return loss[0], scores[:]

        data = training.decode(*idx_files(cache, 'train'))
        if (len(data[1]), data[2]) != (60000, pixels):
            raise ValueError('expected 60,000 MNIST images of 784 pixels')
        history = training.fit(data, 55000, batch, classes, params, spare, step)
        for name, (mean, accuracy) in zip(('before', 'train', 'validation'), history, strict=True):
            print(f'{name:15} loss={mean:.6f} accuracy={accuracy:.2%}')
        return

    train = dataset(cache, 'train')

    def prepare(data, start):
        images, labels = data
        x, y = floats(batch * pixels), floats(batch * classes)
        x[:] = [p / 255 for p in images[start*pixels:(start+batch)*pixels]]
        targets = labels[start:start+batch]
        for i, digit in enumerate(targets):
            y[i*classes + digit] = 1
        return pointers(x, y, *params), targets

    if mode in ('bench', 'tune', 'compose', 'context'):
        inputs, _ = prepare(train, 0)
        buffers = [loss, scores, *spare]
        outputs = pointers(*buffers)

        def load(name):
            other_header, source = generate(root, name)
            if other_header != header:
                raise SystemExit('Model metadata differs from base')
            return native(source)

        if mode == 'bench':
            baseline, candidate = benchmark(schedule, load('base'), run, batch, inputs, outputs, buffers)
            print('All six outputs match byte for byte.')
            print(f'Median native images/s: base={baseline:.0f} selected({schedule})={candidate:.0f} '
                  f'speedup={candidate/baseline:.2f}x')
            return

        if mode in ('compose', 'context'):
            def full_step(label, source):
                _, rate = benchmark(label, run, native(source), batch, inputs, outputs, buffers)
                print(f'{label}: {rate:.0f} images/s  all six outputs match', flush=True)
                return rate

            _, global_code = generate(root, schedule)
            full_step(f'global {schedule}', global_code)
            experiment(root, mode, full_step)
            full_step(f'global {schedule} recheck', global_code)
            return

        rates = {}

        def score(name):
            if name not in rates:
                _, rate = benchmark(name, run, load(name), batch, inputs, outputs, buffers)
                rates[name] = rate
                print(f'{name:>8}  {rate:9.0f} images/s  all six outputs match', flush=True)
            return rates[name]

        score('greedy')
        command = ['dune', 'exec', 'mlc/mnist.exe', '--', 'tune', str(beam or 'grid')]
        with subprocess.Popen(command, cwd=root, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                              text=True) as search:
            assert search.stdout and search.stdin
            for line in search.stdout:
                action, name = line.split()
                if action == 'best' and name in rates:
                    print(f'Best tile: {name} ({rates[name] / rates["greedy"]:.2f}x greedy)')
                    winner = max(('greedy', name), key=rates.__getitem__)
                    print(f'Recheck: mlc/run mnist bench --schedule {winner}')
                    return
                if action != 'try' or not re.fullmatch(r'[1-9]\d*x[1-9]\d*', name):
                    raise SystemExit(f'Invalid search response: {line.strip()}')
                print(score(name), file=search.stdin, flush=True)
        raise SystemExit('Search stopped without a measured winner')

    def measure(name, data, starts, update):
        nonlocal params, spare
        elapsed = total = correct = 0
        for start in starts:
            inputs, targets = prepare(data, start)
            outputs = pointers(loss, scores, *spare)
            before = time.perf_counter()
            run(inputs, outputs)
            elapsed += time.perf_counter() - before
            if not math.isfinite(loss[0]):
                raise SystemExit(f'Nonfinite loss at {name}, image {start}')
            total += loss[0]
            for i, digit in enumerate(targets):
                row = scores[i*classes:(i+1)*classes]
                correct += row.index(max(row)) == digit
            if update:
                params, spare = spare, params
        count = batch * len(starts)
        print(f'{name:15} loss={total/len(starts):.6f} accuracy={correct/count:.2%} '
              f'native={elapsed:.3f}s {count/elapsed:.0f} images/s', flush=True)

    if mode == 'overfit':
        measure('before', train, [0], False)
        measure('100 updates', train, [0]*100, True)
        measure('after', train, [0], False)
        return
    validation = range(55000, 60000, batch)
    measure('before', train, validation, False)
    measure('train', train, range(0, 55000, batch), True)
    measure('validation', train, validation, False)
    if mode == 'test':
        measure('test', dataset(cache, 't10k'), range(0, 10000, batch), False)
