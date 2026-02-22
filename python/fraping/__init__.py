from scipy.stats import rv_continuous
from scipy.optimize import minimize
from pathlib import Path
import numexpr as ne
import pandas as pd
import numpy as np


class RecoveryModel:

    def __init__(self, distribution: rv_continuous, **params):
        self.distribution = distribution
        self.param_keys = tuple(params.keys())
        self.param_values = tuple(params.values())
        self.dimension = len(params) + 1

    @property
    def initial(self):
        return {'alpha': 1, **dict(zip(self.param_keys, self.param_values))}

    def function(self, x=None):
        if x is None:
            x = list(self.initial.values())

        keys = self.param_keys

        def fun(time, x=x):
            alpha = x[0]
            params = dict(zip(keys, x[1:]))
            return alpha * self.distribution.cdf(time, **params)
        return fun

    def __str__(self):

        return f'Distr({self.distribution.name}, {", ".join([f"{k}={v}" for k, v in zip(self.param_keys, self.param_values)])})'

    def __repr__(self):
        return self.__str__()


class FRAPData:

    def __init__(self, seconds, photo, source, area_source, recovery, control, back=None):
        self.seconds = seconds
        self.photo = photo
        self.recovery = np.array(recovery[source])
        self.control = np.array(control[source])
        self.back = None if back is None else np.array(back[source])
        self.recovery_area = recovery[area_source].iloc[0]
        self.control_area = control[area_source].iloc[0]
        self.back_area = None if back is None else back[area_source].iloc[0]
        time = np.linspace(0, self.seconds, len(self.recovery))
        self.time = time - time[self.photo - 1]

    def fluorescence_model(self,
                           model: RecoveryModel,
                           formula='(ra - ba) / ca',
                           method='L-BFGS-B'
                           ) -> dict:
        serie = self.fluorescence(formula=formula,
                                  time=None,
                                  normalize=True,
                                  after_bleach=True,
                                  norm_range=(0, 1))

        time = serie.index.to_numpy()
        fluorescence = serie.values
        x0 = np.array(list(model.initial.values()))
        fun = model.function()

        def error2(x):
            dif = fun(time, x=x) - fluorescence
            return np.log1p(dif * dif).sum()

        result = minimize(error2,
                          x0,
                          method=method)
        return {
            'model': lambda time: fun(time, x=result.x),
            'parameters': {
                'alpha': result.x[0],
                **{k: result.x[i+1] for i, k in enumerate(model.param_keys)}
            },
            'loss': result.fun,
            'converged': result.success,
            'message': result.message,
            'optimization': {
                'method': method,
                'iterations': result.nit,
                'function_evaluations': result.nfev,
                'jacobian_evaluations': result.njev
            }
        }

    def fluorescence(self,
                     formula='(ra - ba) / ca',
                     time=None,
                     normalize=True,
                     after_bleach=True,
                     norm_range=(0, 1)) -> pd.Series:
        r = self.recovery
        c = self.control
        b = 0 if self.back is None else self.back
        ra = r / self.recovery_area
        ca = c / self.control_area
        ba = 0 if self.back is None else (b / self.back_area)

        values = ne.evaluate(formula,
                             local_dict={'r': r, 'b': b, 'c': c,
                                         'ra': ra, 'ba': ba, 'ca': ca})
        if normalize:
            values = (values[self.photo - 1] - values) / \
                (values[self.photo - 1] - values[0])
            values = norm_range[0] + \
                (norm_range[1] - norm_range[0]) * values
        index = self.time.copy()

        if after_bleach:
            index = index[self.photo - 1:]
            values = values[self.photo - 1:]

        if time is None:
            serie = pd.Series(values, index=index)
        else:
            if isinstance(time, tuple):
                time = np.linspace(time[0], time[1], time[2])
            serie = pd.Series(np.interp(time, index, values), index=time)
        serie.name = 'fluorescence'
        serie.index.name = 'time'
        return serie

    def fitted_fluorescence(self,
                            formula='(ra - ba) / ca',
                            time=None,
                            normalize=True,
                            after_bleach=True,
                            norm_range=(0, 1),
                            model=None,
                            method='L-BFGS-B') -> pd.Series:
        if model is None:
            return self.fluorescence(formula=formula,
                                     time=time,
                                     normalize=normalize,
                                     after_bleach=after_bleach,
                                     norm_range=norm_range)
        elif isinstance(model, RecoveryModel):
            fit = self.fluorescence_model(model=model,
                                          formula=formula,
                                          method=method)

            if time is None:
                time_array = self.time.copy()
                if after_bleach:
                    time_array = time_array[self.photo - 1:]
            else:
                if isinstance(time, tuple):
                    time_array = np.linspace(time[0], time[1], time[2])
                else:
                    time_array = time

            values = fit['model'](time_array)

            if normalize:
                values = norm_range[0] + \
                    (norm_range[1] - norm_range[0]) * values
            else:
                r = self.recovery
                c = self.control
                b = 0 if self.back is None else self.back
                ra = r / self.recovery_area
                ca = c / self.control_area
                ba = 0 if self.back is None else (b / self.back_area)

                raw_values = ne.evaluate(formula,
                                         local_dict={'r': r, 'b': b, 'c': c,
                                                     'ra': ra, 'ba': ba, 'ca': ca})
                v_photo = raw_values[self.photo - 1]
                v_0 = raw_values[0]
                values = v_photo - values * (v_photo - v_0)

            serie = pd.Series(values, index=time_array)
            serie.name = 'fluorescence'
            serie.index.name = 'time'
            return serie
        else:
            raise TypeError(
                "model must be None or an instance of RecoveryModel")

    def __str__(self):
        return f'FRAPData(seconds={self.seconds}, photo={self.photo}, points={len(self.recovery)})'

    def __repr__(self):
        return self.__str__()


class FRAPDataset:

    def __init__(self, name):
        self.name = name
        self.replicates = []

    def from_excel(self, seconds, photo, source, area, path, sheets=None) -> 'FRAPDataset':
        if sheets is None:
            recovery = 'recovery'
            control = 'control'
            back = 'back'
        for file in Path.cwd().glob(path):
            dfs = pd.read_excel(file, sheet_name=None)
            self.replicates.append(FRAPData(seconds=seconds,
                                            photo=photo,
                                            source=source,
                                            area_source=area,
                                            recovery=dfs[recovery],
                                            control=dfs[control],
                                            back=dfs[back]))
        return self

    def fluorescence_model(self,
                           model: RecoveryModel,
                           formula='(ra - ba) / ca',
                           method='L-BFGS-B'):
        results = []
        for replicate, data in enumerate(self.replicates):
            res = data.fluorescence_model(model=model,
                                          formula=formula,
                                          method=method)
            res['replicate'] = replicate
            results.append(res)
        return pd.DataFrame(results)

    def fluorescence(self,
                     formula='(ra - ba) / ca',
                     time=(),
                     normalize=True,
                     after_bleach=True,
                     norm_range=(0, 1),
                     model=None,
                     method='L-BFGS-B') -> pd.DataFrame:
        if not time and time is not None:
            time = self.time_grid(after_bleach=after_bleach)
        df_list = []
        for replicate, data in enumerate(self.replicates):
            df = data.fitted_fluorescence(formula=formula,
                                          time=time,
                                          normalize=normalize,
                                          after_bleach=after_bleach,
                                          norm_range=norm_range,
                                          model=model,
                                          method=method).reset_index()
            df['replicate'] = replicate
            df_list.append(df)
        if df_list:
            result_df = pd.concat(df_list)
            if model is not None:
                result_df['model'] = model.distribution.name
            return result_df

    def time_range(self, after_bleach=True):
        pass
        sup = [x.time[-1] for x in self.replicates]
        if after_bleach:
            inf = np.zeros(len(sup))
        else:
            inf = [x.time[0] for x in self.replicates]
        return np.stack([inf, sup], axis=1)

    def time_points(self, after_bleach=True):
        if after_bleach:
            return np.array([len(x.time) - x.photo + 1 for x in self.replicates])
        return np.array([len(x.time) for x in self.replicates])

    def time_grid(self, size=None, after_bleach=True, common_start=False, common_end=True, force_zero=True):
        if size is None:
            size = int(
                np.ceil(self.time_points(after_bleach=after_bleach).mean()))
        time_range = self.time_range(after_bleach=after_bleach)
        start = max(time_range[:, 0]) if common_start else min(
            time_range[:, 0])
        end = min(time_range[:, 1]) if common_end else max(time_range[:, 1])

        if force_zero and start < 0 < end:
            if size == 1:
                return np.array([start])
            elif size == 2:
                return np.array([start, 0.0])
            else:
                p_left = (0 - start) / (end - start)
                size1 = int(np.round(p_left * (size - 1))) + 1
                if size1 < 2:
                    size1 = 2
                size2 = size + 1 - size1

                if size2 < 2:
                    size2 = 2
                    size1 = size + 1 - size2
                left_grid = np.linspace(start, 0, size1)
                right_grid = np.linspace(0, end, size2)[1:]
                return np.concatenate([left_grid, right_grid])

        return np.linspace(start, end, size)

    def __str__(self):
        return f'FRAPDataset({self.name})'

    def __repr__(self):
        return self.__str__()
