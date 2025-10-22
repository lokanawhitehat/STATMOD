from distance import distance
import numpy as np

def test_d():
    assert np.isclose(distance(np.array([3, 4]), np.zeros(2)), 5.0)
