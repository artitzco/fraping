from scipy.stats import (
    rv_continuous, expon, gamma, chi2, weibull_min, pareto,
    lognorm, invgamma, invgauss, rayleigh, maxwell
)


class RecoveryModel:
    def __init__(self, distribution: rv_continuous, **params):
        self.distribution = distribution
        self.param_keys = tuple(params.keys())
        self.param_values = tuple(params.values())
        self.dimension = len(params) + 1

    @property
    def initial(self):
        return {'alpha': 1.0, **dict(zip(self.param_keys, self.param_values))}

    def function(self, x=None):
        if x is None:
            x = list(self.initial.values())

        keys = self.param_keys

        def fun(time, x=x):
            alpha = x[0]
            params = dict(zip(keys, x[1:]))
            # Por defecto, loc es 0 en las distribuciones de scipy
            return alpha * self.distribution.cdf(time, **params)
        return fun

    def __str__(self):
        return f'{self.__class__.__name__}({", ".join([f"{k}={v}" for k, v in zip(self.param_keys, self.param_values)])})'

    def __repr__(self):
        return self.__str__()


class ExponModel(RecoveryModel):
    def __init__(self, scale=1.0):
        super().__init__(expon, scale=scale)


class GammaModel(RecoveryModel):
    def __init__(self, a=1.0, scale=1.0):
        super().__init__(gamma, a=a, scale=scale)


class Chi2Model(RecoveryModel):
    def __init__(self, df=1.0, scale=1.0):
        super().__init__(chi2, df=df, scale=scale)


class WeibullModel(RecoveryModel):
    def __init__(self, c=1.0, scale=1.0):
        super().__init__(weibull_min, c=c, scale=scale)


class ParetoModel(RecoveryModel):
    def __init__(self, b=1.0, scale=1.0):
        super().__init__(pareto, b=b, scale=scale)

    def function(self, x=None):
        if x is None:
            x = list(self.initial.values())

        keys = self.param_keys

        def fun(time, x=x):
            alpha = x[0]
            params = dict(zip(keys, x[1:]))
            # Forzamos loc = -scale para que en `pareto` el soporte comience siempre en 0
            if 'scale' in params:
                params['loc'] = -params['scale']
            return alpha * self.distribution.cdf(time, **params)
        return fun


class LogNormModel(RecoveryModel):
    def __init__(self, s=1.0, scale=1.0):
        super().__init__(lognorm, s=s, scale=scale)


class InvGammaModel(RecoveryModel):
    def __init__(self, a=1.0, scale=1.0):
        super().__init__(invgamma, a=a, scale=scale)


class InvGaussModel(RecoveryModel):
    def __init__(self, mu=1.0, scale=1.0):
        super().__init__(invgauss, mu=mu, scale=scale)


class RayleighModel(RecoveryModel):
    def __init__(self, scale=1.0):
        super().__init__(rayleigh, scale=scale)


class MaxwellModel(RecoveryModel):
    def __init__(self, scale=1.0):
        super().__init__(maxwell, scale=scale)
