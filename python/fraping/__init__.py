from pathlib import Path
import numexpr as ne
import pandas as pd
import numpy as np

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
        self.time = np.linspace(0, self.seconds, len(self.recovery))

    def fluorescence(self,
                     formule='(ra - ba) / ca',
                     time=None,
                     standardized=True,
                     after_bleaching=True,
                     adjust_time=True,
                     standardize_limits=(0, 1)):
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

        if adjust_time:
            index = self.time.copy() - self.time[self.photo - 1]
        else:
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
        return serie


class FRAPDataFrame:

    def __init__(self, name):
        self.name = name
        self.frap_data = []

    def from_excel(self, seconds, photo, source, area, path, sheets=None):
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
    
    def __str__(self):
        return f'FRAPDataFrame({self.name})'

    def __repr__(self):
        return self.__str__()