"""Generate the integer resampling counts used by the R block bootstrap."""

from pathlib import Path
import sys
from tempfile import NamedTemporaryFile

import numpy as np


def main():
    blocks, seed, reps = map(int, sys.argv[1:4])
    output = Path(sys.argv[4])
    generator = np.random.default_rng(seed)
    weights = generator.multinomial(blocks, np.full(blocks, 1 / blocks), reps)
    with NamedTemporaryFile(dir=output.parent, delete=False) as stream:
        weights.astype("<i4").tofile(stream)
    Path(stream.name).replace(output)


if __name__ == "__main__":
    main()
