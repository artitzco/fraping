from scipy.stats import rv_continuous
from pathlib import Path
import numexpr as ne
import pandas as pd
import numpy as np


class FitModel:
    def __init__(self, distr: rv_continuous, **params):
        self.distr = distr
        self.params = params
        self.dim = len(params) + 1

    def fit(self, time):
        x_0 = (1, *self.params.values())

        def fun(x=x_0):
            alpha = x[0]
            params = {k: x[i+1] for i, k in enumerate(self.params.keys())}
            return alpha * self.distr.cdf(time, **params)
        return fun

    def __str__(self):

        return f'Distr({self.distr.name}, {', '.join([f'{k}={v}' for k, v in self.params.items()])})'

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

    def fluorescence(self,
                     formule='(ra - ba) / ca',
                     time=None,
                     standardized=True,
                     after_bleaching=True,
                     standardize_limits=(0, 1)) -> pd.Series:
        r = self.recovery
        c = self.control
        b = 0 if self.back is None else self.back
        ra = r / self.recovery_area
        ca = c / self.control_area
        ba = 0 if self.back is None else (b / self.back_area)

        values = ne.evaluate(formule, local_dict={'r': r, 'b': b, 'c': c,
                                                  'ra': ra, 'ba': ba, 'ca': ca})
        if standardized:
            values = (values[self.photo - 1] - values) / \
                (values[self.photo - 1] - values[0])
            values = standardize_limits[0] + \
                (standardize_limits[1] - standardize_limits[0]) * values
        index = self.time.copy()

        if after_bleaching:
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

    def fit_luorescence(self,
                        model: FitModel,
                        formule='(ra - ba) / ca',
                        time=None
                        ) -> pd.Series:

        serie = self.fluorescence(formule=formule,
                                  time=None,
                                  standardized=True,
                                  after_bleaching=True,
                                  standardize_limits=(0, 1))

        pass


class FRAPDataFrame:

    def __init__(self, name):
        self.name = name
        self.frap_data = []

    def from_excel(self, seconds, photo, source, area, path, sheets=None) -> 'FRAPDataFrame':
        if sheets is None:
            recovery = 'recovery'
            control = 'control'
            back = 'back'
        for file in Path.cwd().glob(path):
            dfs = pd.read_excel(file, sheet_name=None)
            self.frap_data.append(FRAPData(seconds=seconds,
                                           photo=photo,
                                           source=source,
                                           area_source=area,
                                           recovery=dfs[recovery],
                                           control=dfs[control],
                                           back=dfs[back]))
        return self

    def fluorescence(self,
                     formule='(ra - ba) / ca',
                     time=(),
                     standardized=True,
                     after_bleaching=True,
                     standardize_limits=(0, 1)) -> pd.DataFrame:
        if not time and time is not None:
            time = self.time(after_bleaching=after_bleaching)
        df_list = []
        for expr, data in enumerate(self.frap_data):
            df = data.fluorescence(formule=formule,
                                   time=time,
                                   standardized=standardized,
                                   after_bleaching=after_bleaching,
                                   standardize_limits=standardize_limits).reset_index()
            df['expr'] = expr
            df_list.append(df)
        if df_list:
            return pd.concat(df_list)

    def time_range(self, after_bleaching=True):
        pass
        sup = [x.time[-1] for x in self.frap_data]
        if after_bleaching:
            inf = np.zeros(len(sup))
        else:
            inf = [x.time[0] for x in self.frap_data]
        return np.stack([inf, sup], axis=1)

    def points(self, after_bleaching=True):
        if after_bleaching:
            return np.array([len(x.time) - x.photo + 1 for x in self.frap_data])
        return np.array([len(x.time) for x in self.frap_data])

    def time(self, size=None, after_bleaching=True, inner=True):
        if size is None:
            size = int(
                np.ceil(self.points(after_bleaching=after_bleaching).mean()))
        time_range = self.time_range(after_bleaching=after_bleaching)
        if inner:
            start = max(time_range[:, 0])
            end = min(time_range[:, 1])
        else:
            start = min(time_range[:, 0])
            end = max(time_range[:, 1])
        return np.linspace(start, end, size)

    def __str__(self):
        return f'FRAPDataFrame({self.name})'

    def __repr__(self):
        return self.__str__()
