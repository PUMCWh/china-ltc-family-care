"""Draw county bootstrap multiplicities for the two 2013 care-task samples."""
import sys
import numpy as np

seed, draws = map(int, sys.argv[1:3])
rng = np.random.default_rng(seed)
for path, size in zip(sys.argv[3::2], map(int, sys.argv[4::2])):
    np.savetxt(path, rng.multinomial(size, np.full(size, 1 / size), size=draws),
               fmt="%d", delimiter=",")

