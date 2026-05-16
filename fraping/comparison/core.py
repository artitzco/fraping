from dataclasses import dataclass, field
from typing import List

import numpy as np
import pandas as pd

from ..data import FRAPDataset
from ..models import RecoveryModel


class Fluorescence:

    def __init__(self,
                 dataset: FRAPDataset,
                 formula='(ra - ba) / ca',
                 normalize=True,
                 after_bleach=True,
                 norm_range=(0, 1),
                 model=None,
                 nsim=None,
                 loss='log1p',
                 method='simple',
                 seed=None,
                 label=None):
        if not isinstance(dataset, FRAPDataset):
            raise TypeError('dataset must be an instance of FRAPDataset')
        if not isinstance(formula, str):
            raise TypeError('formula must be a string')
        if method not in ('simple', 'copula'):
            raise ValueError("method must be 'simple' or 'copula'")
        if nsim is not None and not isinstance(nsim, int):
            raise TypeError('nsim must be None or int')
        if nsim is not None and nsim <= 0:
            raise ValueError('nsim must be greater than 0')

        self.dataset = dataset
        self.formula = formula
        self.normalize = normalize
        self.after_bleach = after_bleach
        self.norm_range = norm_range
        
        if isinstance(model, type) and issubclass(model, RecoveryModel):
            self.model = model()
        else:
            self.model = model
            
        self.nsim = nsim
        self.loss = loss
        self.method = method
        self.seed = seed
        self.label = label if label is not None else self._default_label()

    def _default_label(self):
        parts = [self.dataset.name]
        if self.model is not None:
            model_name = getattr(self.model, 'name', str(self.model))
            parts.append(model_name)
        if self.nsim is not None:
            parts.append('simulated')
        return ' - '.join(parts)

    def dataframe(self, time=None):
        return self.dataset.fluorescence(
            formula=self.formula,
            time=time,
            normalize=self.normalize,
            after_bleach=self.after_bleach,
            norm_range=self.norm_range,
            model=self.model,
            nsim=self.nsim,
            loss=self.loss,
            method=self.method,
            seed=self.seed
        )

    def __repr__(self):
        return (
            f"Fluorescence(label={self.label}, dataset={self.dataset.name}, "
            f"formula='{self.formula}', normalize={self.normalize}, "
            f"after_bleach={self.after_bleach}, model={self.model}, "
            f"nsim={self.nsim}, method='{self.method}')"
        )


@dataclass
class ComparisonResult:
    results: pd.DataFrame
    methods: List[str] = field(default_factory=list)


class FluorescenceComparison:
    """
    Builds comparable fluorescence tables and runs registered comparison
    methods.

    Methods are plain callables registered via ``add_method``.  Pointwise
    methods receive a ``dict[str, np.ndarray]`` (one entry per group) and
    return a ``dict`` with the metrics for that time point.  Global methods
    receive the full aligned ``pd.DataFrame`` plus the time array and return
    a ``pd.DataFrame`` of results.
    """

    def __init__(self, after_bleach=True):
        self.after_bleach = after_bleach
        self.fluorescences = []
        self._methods = {}  # name -> {'func': callable, 'pointwise': bool}

    # -- Fluorescence management ------------------------------------------

    def add(self,
            dataset: FRAPDataset,
            formula='(ra - ba) / ca',
            normalize=True,
            norm_range=(0, 1),
            model=None,
            nsim=None,
            loss='log1p',
            method='simple',
            seed=None,
            label=None):
        fluorescence = Fluorescence(
            dataset=dataset,
            formula=formula,
            normalize=normalize,
            after_bleach=self.after_bleach,
            norm_range=norm_range,
            model=model,
            nsim=nsim,
            loss=loss,
            method=method,
            seed=seed,
            label=label
        )
        
        if any(f.label == fluorescence.label for f in self.fluorescences):
            raise ValueError(f"Duplicate label found: '{fluorescence.label}'. Use a unique label for each dataset/model combination.")
            
        self.fluorescences.append(fluorescence)
        return self

    # -- Method registration ----------------------------------------------

    def add_method(self, name, func, pointwise=True):
        """Register a comparison function.

        Parameters
        ----------
        name : str
            Identifier for the method (used as MultiIndex level-0 label).
        func : callable
            * If *pointwise* is ``True``, ``func(groups, **kwargs)`` where
              *groups* is ``dict[str, np.ndarray]``.  Must return a ``dict``.
            * If *pointwise* is ``False``, ``func(data, time, **kwargs)``
              where *data* is the aligned ``pd.DataFrame`` and *time* is a
              ``np.ndarray``.  Must return a ``pd.DataFrame``.
        pointwise : bool, default True
            Whether the function should be called once per time point.
        """
        if not callable(func):
            raise TypeError('func must be callable')
        self._methods[name] = {'func': func, 'pointwise': pointwise}
        return self

    # -- Comparison execution ---------------------------------------------

    def compare(self, time=None, **kwargs):
        """Run all registered methods and return a consolidated result.

        Parameters
        ----------
        time : array-like, optional
            Custom time grid.  If ``None``, a common grid is computed.
        **kwargs
            Extra arguments forwarded to every registered function.

        Returns
        -------
        ComparisonResult
            ``results`` is a ``pd.DataFrame``.  When multiple methods are
            registered the columns are a ``pd.MultiIndex`` (level 0 = method
            name, level 1 = metric name).
        """
        if not self.fluorescences:
            raise ValueError('No fluorescences were added')
        if not self._methods:
            raise ValueError('No comparison methods were registered')

        time_values, data = self._prepare_data(time)
        partial_frames = {}

        for name, entry in self._methods.items():
            if entry['pointwise']:
                df = self._run_pointwise(
                    name, entry['func'], data, time_values, **kwargs
                )
            else:
                df = entry['func'](data, time_values, **kwargs)
            partial_frames[name] = df

        method_names = list(partial_frames.keys())

        if len(partial_frames) == 1:
            results = partial_frames[method_names[0]]
        else:
            results = self._consolidate_multiindex(partial_frames)

        return ComparisonResult(results=results, methods=method_names)

    # -- Time helpers (unchanged) -----------------------------------------

    def time_range(self):
        if len(self.fluorescences) == 0:
            raise ValueError('No fluorescences were added')

        sup = []
        inf = []
        for fluorescence in self.fluorescences:
            ranges = fluorescence.dataset.time_range(
                after_bleach=self.after_bleach)
            sup.extend(ranges[:, 1].tolist())
            inf.extend(ranges[:, 0].tolist())
        return np.stack([np.array(inf), np.array(sup)], axis=1)

    def time_points(self):
        if len(self.fluorescences) == 0:
            raise ValueError('No fluorescences were added')

        points = []
        for fluorescence in self.fluorescences:
            p = fluorescence.dataset.time_points(after_bleach=self.after_bleach)
            points.extend(p.tolist())
        return np.array(points)

    def time_grid(self, size=None, common_start=False, common_end=True, force_zero=True):
        points = self.time_points()
        if size is None:
            size = int(np.ceil(points.mean()))

        time_range = self.time_range()
        start = max(time_range[:, 0]) if common_start else min(time_range[:, 0])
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

    def clear(self):
        self.fluorescences.clear()
        self._methods.clear()
        return self

    def __len__(self):
        return len(self.fluorescences)

    def __repr__(self):
        return (
            "FluorescenceComparison("
            f"fluorescences={len(self.fluorescences)}, "
            f"methods={len(self._methods)}, "
            f"after_bleach={self.after_bleach})"
        )

    # -- Internal helpers -------------------------------------------------

    def _prepare_data(self, time):
        """Build the aligned time grid and concatenated DataFrame."""
        if time is None:
            time_values = self.time_grid()
            if self.after_bleach:
                time_values = time_values[time_values != 0]
        else:
            time_values = np.asarray(time)

        frames = []
        for index, fluorescence in enumerate(self.fluorescences):
            df = fluorescence.dataframe(time=time_values)
            if df is None:
                continue
            df = df.copy()
            df['fluorescence_id'] = index
            df['fluorescence_label'] = fluorescence.label
            frames.append(df)

        data = pd.concat(frames, ignore_index=True) if frames else pd.DataFrame()
        return time_values, data

    def _run_pointwise(self, name, func, data, time_values, **kwargs):
        """Iterate over the time grid and call *func* at each point."""
        rows = []
        for t in time_values:
            time_slice = data[data['time'] == t]
            groups = {}
            for fid, sub in time_slice.groupby('fluorescence_id', sort=True):
                label = sub['fluorescence_label'].iloc[0]
                groups[label] = sub['value'].dropna().to_numpy()

            result_dict = func(groups, **kwargs)
            result_dict['time'] = t
            rows.append(result_dict)

        return pd.DataFrame(rows)

    @staticmethod
    def _consolidate_multiindex(partial_frames):
        """Merge per-method DataFrames into a single MultiIndex DataFrame.

        Each DataFrame is expected to share a ``time`` column which becomes
        the index of the consolidated frame.  The remaining columns are
        nested under a top-level label equal to the method name.
        """
        pieces = []
        for method_name, df in partial_frames.items():
            indexed = df.set_index('time') if 'time' in df.columns else df
            indexed.columns = pd.MultiIndex.from_product(
                [[method_name], indexed.columns]
            )
            pieces.append(indexed)

        return pd.concat(pieces, axis=1).reset_index()
