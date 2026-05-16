import hashlib
import warnings
from scipy.stats import (
    expon, gamma, chi2, weibull_min, pareto,
    lognorm, invgamma, invgauss, rayleigh, maxwell
)


class RecoveryModel:
    _alpha_bounds = (0, 1)

    def __init__(self, distribution, method='L-BFGS-B', bounds=None, suffix=None, **params):
        self.base_name = self.__class__.__name__
        self.suffix = self._normalize_suffix(suffix)
        self.distribution = distribution
        self.method = method
        self.param_keys = tuple(params.keys())
        self.param_values = tuple(params.values())
        self.dimension = len(params) + 1
        self._bounds = {k: v for k, v in (
            bounds or {}).items() if k != 'alpha'}

    @staticmethod
    def _normalize_suffix(suffix):
        if suffix is None:
            return None
        suffix = str(suffix).strip()
        if not suffix:
            return None
        return suffix.lstrip('_')

    def _compose_name(self):
        if self.suffix is None:
            name = self.base_name
        else:
            name = f"{self.base_name}_{self.suffix}"
        if name.lower() == 'source':
            raise ValueError("Model name cannot be 'source' (reserved for raw data label).")
        return name

    @property
    def name(self):
        return self._compose_name()

    @property
    def bounds_list(self):
        """Return list of (lower, upper) bounds in order: [alpha, *params]."""
        result = [self._alpha_bounds]
        for k in self.param_keys:
            result.append(self._bounds.get(k, (None, None)))
        return result

    @property
    def id(self):
        m = hashlib.md5()
        m.update(self.name.encode())
        m.update(self.distribution.name.encode())
        m.update(self.method.encode())
        for k, v in zip(self.param_keys, self.param_values):
            m.update(k.encode())
            m.update(str(v).encode())
        if self._bounds:
            for k in sorted(self._bounds.keys()):
                m.update(f'bound:{k}'.encode())
                m.update(str(self._bounds[k]).encode())
        return m.hexdigest()

    def __hash__(self):
        return hash(self.id)

    def __eq__(self, other):
        if not isinstance(other, RecoveryModel):
            return False
        return self.id == other.id

    @property
    def initial(self):
        return {'alpha': 1.0, **dict(zip(self.param_keys, self.param_values))}

    def eval(self, time, **params):
        alpha = params.pop('alpha', 1.0)
        return alpha * self.distribution.cdf(time, **params)

    def function(self):
        keys = self.param_keys
        cdf = self.distribution.cdf

        def fun(time, x):
            return x[0] * cdf(time, **dict(zip(keys, x[1:])))
        return fun

    def __repr__(self):
        params = ", ".join(f"{k}={v}" for k, v in zip(self.param_keys, self.param_values))
        return f"<{self.__class__.__name__}(name='{self.name}', {params})>"

    def __str__(self):
        return self.__repr__()

    def set_suffix(self, suffix):
        """Set or clear the model suffix and return self for chaining."""
        self.suffix = self._normalize_suffix(suffix)
        return self

    def rename(self, new_name):
        """Backward-compatible alias for :meth:`set_suffix`."""
        warnings.warn(
            "rename() is deprecated; use set_suffix() to add or update the model suffix.",
            DeprecationWarning,
            stacklevel=2,
        )
        return self.set_suffix(new_name)


class Expon(RecoveryModel):
    def __init__(self, scale=10.0, method='L-BFGS-B', bounds=None, suffix=None):
        super().__init__(expon, method=method, bounds=bounds, suffix=suffix, scale=float(scale))


class Gamma(RecoveryModel):
    def __init__(self, a=1.0, scale=10.0, method='L-BFGS-B', bounds=None, suffix=None):
        super().__init__(gamma, method=method,
                         bounds=bounds, suffix=suffix, a=float(a), scale=float(scale))


class Chi2(RecoveryModel):
    def __init__(self, df=1.0, scale=10.0, method='L-BFGS-B', bounds=None, suffix=None):
        super().__init__(chi2, method=method,
                         bounds=bounds, suffix=suffix, df=float(df), scale=float(scale))


class Weibull(RecoveryModel):
    def __init__(self, c=1.0, scale=10.0, method='L-BFGS-B', bounds=None, suffix=None):
        super().__init__(weibull_min, method=method,
                         bounds=bounds, suffix=suffix, c=float(c), scale=float(scale))


class LogNorm(RecoveryModel):
    def __init__(self, s=1.0, scale=1.0, method='L-BFGS-B', bounds=None, suffix=None):
        super().__init__(lognorm, method=method,
                         bounds=bounds, suffix=suffix, s=float(s), scale=float(scale))


class InvGamma(RecoveryModel):
    def __init__(self, a=1.0, scale=1.0, method='L-BFGS-B', bounds=None, suffix=None):
        super().__init__(invgamma, method=method,
                         bounds=bounds, suffix=suffix, a=float(a), scale=float(scale))


class InvGauss(RecoveryModel):
    def __init__(self, mu=10.0, scale=1.0, method='L-BFGS-B', bounds=None, suffix=None):
        super().__init__(invgauss, method=method,
                         bounds=bounds, suffix=suffix, mu=float(mu), scale=float(scale))


class Rayleigh(RecoveryModel):
    def __init__(self, scale=10.0, method='L-BFGS-B', bounds=None, suffix=None):
        super().__init__(rayleigh, method=method,
                         bounds=bounds, suffix=suffix, scale=float(scale))


class Maxwell(RecoveryModel):
    def __init__(self, scale=10.0, method='L-BFGS-B', bounds=None, suffix=None):
        super().__init__(maxwell, method=method, bounds=bounds, suffix=suffix, scale=float(scale))



