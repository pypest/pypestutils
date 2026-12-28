"""Tests for correlate_fields and the multivariate field generators."""

import numpy as np
import pytest

from pypestutils.pestutilslib import PestUtilsLib, PestUtilsLibError

CORR = np.array([[1.0, 0.8, -0.4], [0.8, 1.0, -0.1], [-0.4, -0.1, 1.0]])


@pytest.fixture
def lib():
    lib = PestUtilsLib()
    yield lib
    lib.free_all_memory()


@pytest.fixture
def grid():
    x, y = np.meshgrid(np.arange(12.0), np.arange(10.0))
    x, y = x.ravel(), y.ravel()
    active = np.ones(x.size, dtype=int)
    active[::11] = 0
    return x, y, active


def matrix_root(corr, sqrttype):
    if sqrttype == "cholesky":
        return np.linalg.cholesky(corr)
    w, v = np.linalg.eigh(corr)
    return (v * np.sqrt(w)) @ v.T


def fgen2d(lib, grid, z, corr, mean=0.0, var=1.0, transtype=0, aa=3.0, **kwargs):
    x, y, active = grid
    return lib.fieldgen2d_sva_mv_z(
        x,
        y,
        1.0,
        active,
        mean,
        var,
        aa,
        2.0,
        30.0,
        transtype,
        2,
        1.0,
        z,
        corr,
        **kwargs,
    )


def fgen3d(lib, grid, z, corr, mean=0.0, var=1.0, transtype=0, aa=3.0, **kwargs):
    x, y, active = grid
    return lib.fieldgen3d_sva_mv_z(
        x,
        y,
        0.3 * x,
        1.0,
        1.0,
        active,
        mean,
        var,
        aa,
        2.0,
        1.5,
        30.0,
        10.0,
        5.0,
        transtype,
        2,
        1.0,
        z,
        corr,
        **kwargs,
    )


@pytest.fixture(params=[fgen2d, fgen3d], ids=["2d", "3d"])
def fgen(request):
    return request.param


@pytest.mark.parametrize("sqrttype", ["cholesky", "symmetric"])
def test_matches_numpy(lib, sqrttype):
    """Zones, transforms, node-wise means and variances, inactive nodes."""
    nnode, nreal, nvar = 30, 4, 3
    rng = np.random.default_rng(1)
    fields = rng.standard_normal((nnode, nreal, nvar))
    original = fields.copy()
    corr = np.stack([CORR, np.eye(3)])
    zone = np.arange(nnode) % 2 + 1
    active = np.ones(nnode, dtype=int)
    active[5] = 0
    zone[5] = 99  # ignored, as the node is inactive
    mean = rng.uniform(1.0, 5.0, (nnode, nvar))
    var = rng.uniform(0.1, 2.0, (nnode, nvar))
    res = lib.correlate_fields(
        fields, corr, active, zone, mean, var, ["none", "log", 0], sqrttype
    )
    np.testing.assert_array_equal(fields, original)
    roots = [matrix_root(c, sqrttype) for c in corr]
    for j in range(nnode):
        if active[j] == 0:
            np.testing.assert_array_equal(res[j], original[j])
            continue
        dev = original[j] @ roots[zone[j] - 1].T * np.sqrt(var[j])
        expected = mean[j] + dev
        expected[:, 1] = mean[j, 1] * 10 ** dev[:, 1]
        np.testing.assert_allclose(res[j], expected, rtol=1e-10)


@pytest.mark.parametrize("sqrttype", ["cholesky", "symmetric"])
def test_correlation_with_different_ranges(lib, grid, fgen, sqrttype):
    """The target correlation holds even if averaging functions differ."""
    active = grid[2]
    z = np.random.default_rng(2).standard_normal((active.size, 4000, 3))
    res = fgen(lib, grid, z, CORR, var=0.5, aa=[1.5, 3.0, 6.0], sqrttype=sqrttype)
    assert res.shape == z.shape
    assert np.all(res[active == 0] == 0.0)
    sample = np.array([np.corrcoef(res[j].T) for j in np.flatnonzero(active)])
    np.testing.assert_allclose(sample.mean(axis=0), CORR, atol=0.02)
    assert np.abs(sample - CORR).max() < 0.1
    np.testing.assert_allclose(res[active != 0].var(axis=1), 0.5, rtol=0.15)


def test_identity_matches_single_variable(lib, grid):
    """Uncorrelated variables equal separate fieldgen2d_sva_z calls, whether
    or not they share an averaging function."""
    x, y, active = grid
    z = np.random.default_rng(3).standard_normal((x.size, 3, 3))
    aa = [2.0, 4.0, 2.0]
    res = fgen2d(lib, grid, z, np.eye(3), 2.0, 0.5, [0, 1, 0], aa)
    for v in range(3):
        one = lib.fieldgen2d_sva_z(
            x, y, 1.0, active, 2.0, 0.5, aa[v], 2.0, 30.0, v % 2, 2, 1.0, z[:, :, v]
        )
        np.testing.assert_allclose(res[:, :, v], one, rtol=1e-12)


def test_cholesky_preserves_first_variable(lib, grid, fgen):
    active = grid[2]
    z = np.random.default_rng(4).standard_normal((active.size, 2, 3))
    aa = [1.5, 3.0, 6.0]
    res = fgen(lib, grid, z, CORR, aa=aa)
    independent = fgen(lib, grid, z, np.eye(3), aa=aa)
    np.testing.assert_allclose(res[:, :, 0], independent[:, :, 0], rtol=1e-12)


@pytest.mark.parametrize("sqrttype", ["cholesky", "symmetric"])
def test_perfect_correlation(lib, sqrttype):
    fields = np.random.default_rng(5).standard_normal((10, 3, 3))
    corr = np.array([[1.0, 1.0, -1.0], [1.0, 1.0, -1.0], [-1.0, -1.0, 1.0]])
    res = lib.correlate_fields(fields, corr, sqrttype=sqrttype)
    np.testing.assert_allclose(res[:, :, 1], res[:, :, 0], atol=1e-7)
    np.testing.assert_allclose(res[:, :, 2], -res[:, :, 0], atol=1e-7)


def test_single_set_and_single_variable(lib, grid, fgen):
    n = grid[0].size
    z = np.random.default_rng(6).standard_normal((n, 2))
    corr = CORR[:2, :2]
    res = fgen(lib, grid, z, corr)
    assert res.shape == (n, 1, 2)
    np.testing.assert_array_equal(res, fgen(lib, grid, z[:, np.newaxis, :], corr))
    assert fgen(lib, grid, z[:, :1], [[1.0]]).shape == (n, 1, 1)


@pytest.mark.parametrize(
    "corr, kwargs, match",
    [
        ([[1.0, 0.5], [0.4, 1.0]], {}, "not symmetric"),
        ([[2.0, 0.5], [0.5, 1.0]], {}, "Diagonal"),
        ([[1.0, 1.5], [1.5, 1.0]], {}, "positive semi-definite"),
        (np.eye(2), {"corrzone": 2}, "CORRZONE"),
        (np.eye(2), {"active": 0}, "ACTIVE"),
        (np.eye(2), {"var": -1.0}, "VAR"),
        (np.eye(2), {"transtype": 2}, "TRANSTYPE"),
        (np.eye(2), {"sqrttype": 3}, "SQRTTYPE"),
    ],
)
def test_library_errors(lib, corr, kwargs, match):
    with pytest.raises(PestUtilsLibError, match=match):
        lib.correlate_fields(np.zeros((5, 1, 2)), corr, **kwargs)


def test_inconsistent_correlations(lib):
    corr = [[1.0, 0.9, 0.9], [0.9, 1.0, -0.9], [0.9, -0.9, 1.0]]
    with pytest.raises(PestUtilsLibError, match="positive semi-definite"):
        lib.correlate_fields(np.zeros((5, 1, 3)), corr)


def test_python_errors(lib, grid, fgen):
    n = grid[0].size
    fields = np.zeros((5, 1, 2))
    with pytest.raises(ValueError, match="'fields' ndim"):
        lib.correlate_fields(fields[:, 0], np.eye(2))
    with pytest.raises(ValueError, match="'corr' shape"):
        lib.correlate_fields(fields, np.eye(3))
    with pytest.raises(ValueError, match="'corr' must contain only finite"):
        lib.correlate_fields(fields, np.full((2, 2), np.nan))
    with pytest.raises(ValueError, match="'mean'"):
        lib.correlate_fields(fields, np.eye(2), mean=np.zeros(3))
    with pytest.raises(ValueError, match="'transtype'"):
        lib.correlate_fields(fields, np.eye(2), transtype=[0, 0, 0])
    with pytest.raises(ValueError, match="'sqrttype'"):
        lib.correlate_fields(fields, np.eye(2), sqrttype="other")
    with pytest.raises(ValueError, match="'z' shape"):
        fgen(lib, grid, np.zeros((n - 1, 2)), np.eye(2))
