from scipy.optimize import minimize
from pathlib import Path
import numexpr as ne
import pandas as pd
import numpy as np

from .simulation import simulate_sample
from .models import RecoveryModel



class FRAPData:

    def __init__(self, seconds, photo, fmin=None, source=None, area_source=None, recovery=None, control=None, back=None):
        self.seconds = seconds
        self.photo = photo
        self.fmin = fmin
        self.recovery = np.array(recovery[source])
        self.control = np.array(control[source])
        self.back = None if back is None else np.array(back[source])
        self.recovery_area = recovery[area_source].iloc[0]
        self.control_area = control[area_source].iloc[0]
        self.back_area = None if back is None else back[area_source].iloc[0]
        time = np.linspace(0, self.seconds, len(self.recovery))
        self.time = time - time[self.photo - 1]
        self._memory = {}

    def fitted_model(self,
                     model: RecoveryModel,
                     formula='(ra - ba) / ca',
                     loss='log1p',
                     bounds=None
                     ) -> dict:
        if isinstance(model, type) and issubclass(model, RecoveryModel):
            model = model()
            
        memory_key = (model.id, formula.replace(' ', ''), loss)
        if memory_key in self._memory:
            return self._memory[memory_key]

        serie = self.fluorescence(formula=formula,
                                  time=None,
                                  normalize=True,
                                  after_bleach=True,
                                  norm_range=(0, 1))

        time = serie.index.to_numpy()
        fluorescence = serie.values
        x0 = np.array(list(model.initial.values()))
        fun = model.function()

        def error_log1p(x):
            dif = fun(time, x=x) - fluorescence
            return np.log1p(dif * dif).sum()

        def error_l1(x):
            dif = fun(time, x=x) - fluorescence
            return np.sum(np.abs(dif))

        error_func = error_l1 if loss == 'L1' else error_log1p

        opt_bounds = bounds if bounds is not None else model.bounds_list

        result = minimize(error_func,
                          x0,
                          method=model.method,
                          bounds=opt_bounds)

        y_pred = fun(time, x=result.x)
        y_true = fluorescence
        n = len(y_true)
        k = len(x0)  # Number of parameters

        mae = np.mean(np.abs(y_pred - y_true))
        mse = np.mean((y_pred - y_true)**2)
        ss_res = np.sum((y_pred - y_true)**2)
        ss_tot = np.sum((y_true - np.mean(y_true))**2)
        r_squared = 1 - (ss_res / ss_tot) if ss_tot != 0 else 0

        if ss_res > 0:
            log_L = -n/2 * np.log(2 * np.pi * ss_res / n) - n/2
            aic = 2 * k - 2 * log_L
            bic = k * np.log(n) - 2 * log_L
        else:
            aic = -np.inf
            bic = -np.inf

        residuals = y_pred - y_true
        if len(residuals) > 1 and ss_res != 0:
            dw = np.sum(np.diff(residuals)**2) / ss_res
        else:
            dw = np.nan

        bounds_dict = {
            'alpha': opt_bounds[0],
            **{k_: opt_bounds[i+1] for i, k_ in enumerate(model.param_keys)}
        }

        res_dict = {
            'model_id': model.id,
            'model': str(model),
            'converged': result.success,
            'message': result.message,
            'optimization': {
                'method': model.method,
                'iterations': result.nit,
                'function_evaluations': result.nfev,
                'jacobian_evaluations': result.njev
            },
            'initial': model.initial,
            'parameters': {
                'alpha': result.x[0],
                **{k_: result.x[i+1] for i, k_ in enumerate(model.param_keys)}
            },
            'bounds': bounds_dict,
            'metrics': {
                'MAE': mae,
                'MSE': mse,
                'R2': r_squared,
                'AIC': aic,
                'BIC': bic,
                'DW': dw
            }
        }

        self._memory[memory_key] = res_dict
        return res_dict

    def _raw_fluorescence(self,
                          time=None,
                          normalize=True,
                          after_bleach=True,
                          norm_range=(0, 1),
                          formula='(ra - ba) / ca') -> pd.Series:
        """Helper to compute raw experimental fluorescence."""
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
            serie = pd.Series(np.interp(time, index, values), index=time)
        serie.name = 'value'
        serie.index.name = 'time'
        return serie

    def fluorescence(self,
                     time=None,
                     normalize=True,
                     after_bleach=True,
                     norm_range=(0, 1),
                     formula='(ra - ba) / ca',
                     model=None,
                     loss='log1p') -> pd.Series:
        """Compute the fluorescence series (raw or model-fitted).

        If ``model`` is None, returns the experimental data.
        If ``model`` is provided, returns the fitted model prediction.
        """
        if model is None:
            return self._raw_fluorescence(formula=formula,
                                          time=time,
                                          normalize=normalize,
                                          after_bleach=after_bleach,
                                          norm_range=norm_range)

        if isinstance(model, type) and issubclass(model, RecoveryModel):
            model = model()

        # Logic from former fitted_fluorescence
        if not isinstance(model, RecoveryModel):
            raise TypeError("model must be an instance of RecoveryModel")

        fit = self.fitted_model(model=model,
                                formula=formula,
                                loss=loss)

        if time is None:
            time_array = self.time.copy()
            if after_bleach:
                time_array = time_array[self.photo - 1:]
        else:
            time_array = time

        values = model.eval(time_array, **fit['parameters'])

        if normalize:
            values = norm_range[0] + \
                (norm_range[1] - norm_range[0]) * values
        else:
            # Handle denormalization using raw values as reference
            raw_F = self._raw_fluorescence(formula=formula,
                                           time=None,
                                           normalize=False,
                                           after_bleach=False)
            raw_values = raw_F.values
            v_photo = raw_values[self.photo - 1]
            v_0 = raw_values[0]
            values = v_photo - values * (v_photo - v_0)

        serie = pd.Series(values, index=time_array)
        serie.name = 'value'
        serie.index.name = 'time'
        return serie

    def _compute_fmax(self, formula, model, loss):
        """Compute f_max depending on whether a model is provided.

        Parameters
        ----------
        formula : str
            Formula used for fluorescence calculation.
        model : RecoveryModel or None
            If provided, f_max is derived from the fitted alpha parameter.
        loss : str
            Loss function for model fitting.

        Returns
        -------
        float
            The computed f_max value.
        """
        if model is None:
            # Case 1: Raw fluorescence data
            F = self.fluorescence(formula=formula,
                                  time=None,
                                  normalize=False,
                                  after_bleach=False)
            return min(F.iloc[-1] / F.iloc[0], 1.0)
        else:
            # Case 2: Parametric model
            fit = self.fitted_model(model=model,
                                    formula=formula,
                                    loss=loss)
            alpha = fit['parameters']['alpha']
            return self.fmin + alpha * (1 - self.fmin)


    def unmobile_fraction(self,
                          formula='(ra - ba) / ca',
                          model=None,
                          loss='log1p'):
        """Compute the immobile fraction (UF).

        UF = (1 - f_max) / (1 - f_min)

        Parameters
        ----------
        formula : str
            Formula for fluorescence calculation.
        model : RecoveryModel or None
            If provided, f_max is derived from the fitted alpha.
        loss : str
            Loss function for model fitting.

        Returns
        -------
        float
        """
        if self.fmin is None:
            raise ValueError("fmin is required to compute the immobile fraction.")
        fmax = self._compute_fmax(formula, model, loss)
        return (1 - fmax) / (1 - self.fmin)

    def mobile_fraction(self,
                        formula='(ra - ba) / ca',
                        model=None,
                        loss='log1p'):
        """Compute the mobile fraction (MF).

        MF = (f_max - f_min) / (1 - f_min)

        Parameters
        ----------
        formula : str
            Formula for fluorescence calculation.
        model : RecoveryModel or None
            If provided, f_max is derived from the fitted alpha.
        loss : str
            Loss function for model fitting.

        Returns
        -------
        float
        """
        if self.fmin is None:
            raise ValueError("fmin is required to compute the mobile fraction.")
        fmax = self._compute_fmax(formula, model, loss)
        return (fmax - self.fmin) / (1 - self.fmin)


    def __str__(self):
        return f'FRAPData(seconds={self.seconds}, photo={self.photo}, points={len(self.recovery)})'

    def __repr__(self):
        return self.__str__()


class FRAPDataset:

    def __init__(self, name):
        self.name = name
        self.replicates = []

    def from_excel(self, seconds, photo, fmin=None, source=None, area=None, path=None, sheets=None) -> 'FRAPDataset':
        if sheets is None:
            recovery = 'recovery'
            control = 'control'
            back = 'back'
        else:
            recovery, control, back = sheets
            
        for file in Path.cwd().glob(path):
            dfs = pd.read_excel(file, sheet_name=None)
            
            back_df = dfs[back] if back is not None and back in dfs else None
            
            self.replicates.append(FRAPData(seconds=seconds,
                                            photo=photo,
                                            fmin=fmin,
                                            source=source,
                                            area_source=area,
                                            recovery=dfs[recovery],
                                            control=dfs[control],
                                            back=back_df))
        return self



    def fitted_model(self,
                     model: RecoveryModel,
                     formula='(ra - ba) / ca',
                     loss='log1p',
                     bounds=None):
        results = []
        for replicate, data in enumerate(self.replicates):
            res = data.fitted_model(model=model,
                                    formula=formula,
                                    bounds=bounds,
                                    loss=loss)
            res['replicate'] = replicate
            results.append(res)
        return pd.DataFrame(results)

    def fitted_parameters(self,
                          model: RecoveryModel,
                          formula='(ra - ba) / ca',
                          loss='log1p'):
        df = self.fitted_model(model=model, formula=formula, loss=loss)
        return pd.DataFrame([p for p in df['parameters']])

    def simulate_parameters(self, model, formula='(ra - ba) / ca', loss='log1p', nsim=100, method='simple', seed=None):
        df = self.fitted_model(model=model, formula=formula, loss=loss)
        param_names = list(df['parameters'].iloc[0].keys())

        # Rearrange to ensure 'alpha' is the first column if it exists
        if 'alpha' in param_names:
            param_names.insert(0, param_names.pop(param_names.index('alpha')))
            predict_alpha = True
        else:
            predict_alpha = False

        X = np.array([[p[k] for k in param_names] for p in df['parameters']])
        X_star = simulate_sample(
            X, nsim=nsim, method=method, seed=seed, predict_alpha=predict_alpha)

        return pd.DataFrame(X_star, columns=param_names)

    def unmobile_fraction(self,
                          formula='(ra - ba) / ca',
                          model=None,
                          loss='log1p',
                          nsim=None,
                          method='simple',
                          seed=None):
        """Compute the immobile fraction (UF) across replicates.

        UF = (1 - f_max) / (1 - f_min)

        Without simulation, delegates to each replicate's
        ``unmobile_fraction``.  With simulation, computes UF from
        simulated alpha values.

        Parameters
        ----------
        formula : str
            Formula for fluorescence calculation.
        model : RecoveryModel or None
            Recovery model for fitting.
        nsim : int or None
            Number of simulations. ``None`` means no simulation.
        loss : str
            Loss function for model fitting.
        method : str
            Simulation method ('simple' or 'copula').
        seed : int or None
            Random seed for reproducibility.

        Returns
        -------
        np.ndarray
        """
        if isinstance(nsim, int) and model is not None:
            # Simulation path: compute from simulated alpha
            fmin = self.replicates[0].fmin
            if fmin is None:
                raise ValueError("fmin is required to compute the immobile fraction.")
            sim = self.simulate_parameters(model=model, formula=formula,
                                           loss=loss, nsim=nsim,
                                           method=method, seed=seed)
            alpha = sim['alpha'].values
            fmax = fmin + alpha * (1 - fmin)
            return (1 - fmax) / (1 - fmin)
        else:
            # No simulation: delegate to each replicate
            return np.array([rep.unmobile_fraction(formula=formula,
                                                    model=model,
                                                    loss=loss)
                             for rep in self.replicates])

    def mobile_fraction(self,
                        formula='(ra - ba) / ca',
                        model=None,
                        loss='log1p',
                        nsim=None,
                        method='simple',
                        seed=None):
        """Compute the mobile fraction (MF) across replicates.

        MF = (f_max - f_min) / (1 - f_min)

        Without simulation, delegates to each replicate's
        ``mobile_fraction``.  With simulation, computes MF from
        simulated alpha values.

        Parameters
        ----------
        formula : str
            Formula for fluorescence calculation.
        model : RecoveryModel or None
            Recovery model for fitting.
        nsim : int or None
            Number of simulations. ``None`` means no simulation.
        loss : str
            Loss function for model fitting.
        method : str
            Simulation method ('simple' or 'copula').
        seed : int or None
            Random seed for reproducibility.

        Returns
        -------
        np.ndarray
        """
        if isinstance(nsim, int) and model is not None:
            # Simulation path: compute from simulated alpha
            fmin = self.replicates[0].fmin
            if fmin is None:
                raise ValueError("fmin is required to compute the mobile fraction.")
            sim = self.simulate_parameters(model=model, formula=formula,
                                           loss=loss, nsim=nsim,
                                           method=method, seed=seed)
            alpha = sim['alpha'].values
            fmax = fmin + alpha * (1 - fmin)
            return (fmax - fmin) / (1 - fmin)
        else:
            # No simulation: delegate to each replicate
            return np.array([rep.mobile_fraction(formula=formula,
                                                  model=model,
                                                  loss=loss)
                             for rep in self.replicates])


    @staticmethod
    def _finalize_result(df):
        """Enforce consistent column types on a fluorescence DataFrame.

        Ensures ``replicate`` is ``Int32``, and ``model`` / ``aggregated``
        are Pandas ``"string"`` dtype.  Missing columns are created with
        'source' or 'raw' respectively. Ensures specific column order.
        """
        df['replicate'] = df['replicate'].astype('Int32')
        if 'aggregated' not in df.columns:
            df['aggregated'] = 'raw'
        df['aggregated'] = df['aggregated'].astype('string')
        if 'model' not in df.columns:
            df['model'] = 'source'
        df['model'] = df['model'].astype('string')
        
        cols = ['time', 'value', 'replicate', 'model', 'aggregated']
        # If there are any unexpected extra columns, keep them at the end
        extra_cols = [c for c in df.columns if c not in cols]
        return df[cols + extra_cols]

    def _apply_aggregation(self, result_df, agg, ctx=None):
        """Apply aggregation functions to a fluorescence DataFrame.

        Parameters
        ----------
        result_df : pd.DataFrame
            Base fluorescence DataFrame with columns 'time', 'value',
            'replicate', and optionally 'model'.
        agg : list
            List that may contain ``None`` (include raw data), string function
            names (e.g. ``'mean'``), ``'MF'``, ``'UF'``, or callables.
        ctx : dict or None
            Context dict with keys: formula, model, nsim, loss, method, seed.
            Required when *agg* contains ``'MF'`` or ``'UF'``.

        Returns
        -------
        pd.DataFrame
            Consolidated DataFrame with an ``aggregated`` column and
            ``replicate`` converted to ``Int32`` (nullable integer).
        """
        parts = []
        fraction_entries = []

        # Normalize nullable dtypes to plain object so that all parts
        # share the same types before concat (_finalize_result will
        # re-apply the correct nullable dtypes at the end).
        for col in ('model', 'aggregated', 'replicate'):
            if col in result_df.columns:
                result_df = result_df.assign(**{col: result_df[col].astype(object)})

        # Only group by 'model' when there are multiple distinct models
        if 'model' in result_df.columns and result_df['model'].nunique(dropna=False) > 1:
            group_keys = ['time', 'model']
        else:
            group_keys = ['time']

        for entry in agg:
            if isinstance(entry, str) and entry.upper() in ('MF', 'UF'):
                fraction_entries.append(entry.upper())
            elif entry is None:
                raw = result_df.copy()
                raw['aggregated'] = 'raw'
                parts.append(raw)
            else:
                grouped = (result_df
                           .groupby(group_keys, sort=False, dropna=False)['value']
                           .agg(entry)
                           .reset_index())
                grouped['replicate'] = pd.NA
                label = entry if isinstance(entry, str) else getattr(entry, '__name__', str(entry))
                grouped['aggregated'] = label
                # Preserve extra columns (e.g. 'model') from the source
                for col in result_df.columns:
                    if col not in grouped.columns:
                        grouped[col] = result_df[col].iloc[0]
                parts.append(grouped)

        if fraction_entries:
            parts.extend(
                self._build_fraction_rows(fraction_entries, ctx)
            )

        if not parts:
            return self._finalize_result(result_df)

        combined = pd.concat(parts, ignore_index=True)
        return self._finalize_result(combined)

    def _build_fraction_rows(self, fraction_entries, ctx):
        """Build DataFrame rows for MF/UF fraction entries.

        Parameters
        ----------
        fraction_entries : list of str
            List of 'MF' and/or 'UF' strings.
        ctx : dict
            Context dict with keys: formula, model, nsim, loss, method, seed.

        Returns
        -------
        list of pd.DataFrame
        """
        parts = []
        for frac_key in fraction_entries:
            if frac_key == 'MF':
                values = self.mobile_fraction(
                    formula=ctx['formula'],
                    model=ctx['model'] if not isinstance(ctx['model'], list) else None,
                    nsim=ctx['nsim'],
                    loss=ctx['loss'],
                    method=ctx['method'],
                    seed=ctx['seed'])
            else:  # UF
                values = self.unmobile_fraction(
                    formula=ctx['formula'],
                    model=ctx['model'] if not isinstance(ctx['model'], list) else None,
                    nsim=ctx['nsim'],
                    loss=ctx['loss'],
                    method=ctx['method'],
                    seed=ctx['seed'])

            model_name = 'source'
            if ctx['model'] is not None and not isinstance(ctx['model'], list):
                model_name = ctx['model'].name

            frac_df = pd.DataFrame({
                'time': np.nan,
                'value': values,
                'replicate': range(len(values)),
                'model': model_name,
                'aggregated': frac_key
            })
            parts.append(frac_df)
        return parts

    def fluorescence(self,
                     time=None,
                     native_time=False,
                     normalize=True,
                     after_bleach=True,
                     norm_range=(0, 1),
                     formula='(ra - ba) / ca',
                     model=None,
                     loss='log1p',
                     nsim=None,
                     method='simple',
                     seed=None,
                     agg=None) -> pd.DataFrame:
        # Build context dict for fraction routing
        _ctx = {
            'formula': formula, 'model': model, 'nsim': nsim,
            'loss': loss, 'method': method, 'seed': seed
        }

        # Validate and instantiate model classes
        models_to_check = model if isinstance(model, list) else [model]
        processed_models = []
        names = []
        for m in models_to_check:
            if m is None:
                processed_models.append(m)
                continue
                
            if isinstance(m, type) and issubclass(m, RecoveryModel):
                m = m()
                
            name = getattr(m, 'name', None)
            if name is not None:
                if name.lower() == 'source':
                    raise ValueError("Model name cannot be 'source' (reserved for raw data label).")
                if name in names:
                    raise ValueError(f"Duplicate model name found: {name}. Add a suffix to the model to ensure uniqueness.")
                names.append(name)
            processed_models.append(m)
            
        model = processed_models if isinstance(model, list) else processed_models[0]
            
        if isinstance(model, list):
            df_list = []
            for m in model:
                df = self.fluorescence(formula=formula, time=time, native_time=native_time,
                                       normalize=normalize, after_bleach=after_bleach,
                                       norm_range=norm_range, model=m, nsim=nsim, loss=loss,
                                       method=method, seed=seed, agg=None)
                df_list.append(df)
            
            if df_list:
                result_df = pd.concat(df_list, ignore_index=True)
            else:
                result_df = pd.DataFrame()
                
            if agg is not None and not result_df.empty:
                if native_time:
                    raise ValueError(
                        "Cannot use 'agg' with 'native_time=True': replicate "
                        "time grids may differ, making groupby aggregation "
                        "unreliable.")
                if not isinstance(agg, list):
                    agg = [agg]
                return self._apply_aggregation(result_df, agg, ctx=_ctx)
            elif not result_df.empty:
                return self._finalize_result(result_df)
            return result_df

        if agg is not None:
            if native_time:
                raise ValueError(
                    "Cannot use 'agg' with 'native_time=True': replicate "
                    "time grids may differ, making groupby aggregation "
                    "unreliable.")
            if not isinstance(agg, list):
                agg = [agg]

            # Check if agg contains ONLY fraction keys (no base data needed)
            only_fractions = all(
                isinstance(e, str) and e.upper() in ('MF', 'UF') for e in agg
            )
            if only_fractions:
                frac_parts = self._build_fraction_rows(
                    [e.upper() for e in agg], _ctx)
                combined = pd.concat(frac_parts, ignore_index=True)
                return self._finalize_result(combined)

        if time is None and not native_time:
            time = self.time_grid(after_bleach=after_bleach)

        if isinstance(nsim, int) and model is not None:
            sim_params = self.simulate_parameters(model=model,
                                                  formula=formula,
                                                  loss=loss,
                                                  nsim=nsim,
                                                  method=method,
                                                  seed=seed)
            if time is not None:
                time_array = np.asarray(time)
            else:
                if native_time and len(self.replicates) > 0:
                    time_array = self.replicates[0].time.copy()
                    if after_bleach:
                        time_array = time_array[self.replicates[0].photo - 1:]
                else:
                    time_array = self.time_grid(after_bleach=after_bleach)

            df_list = []
            for i, params in sim_params.iterrows():
                values = model.eval(time_array, **params.to_dict())
                if normalize:
                    values = norm_range[0] + \
                        (norm_range[1] - norm_range[0]) * values
                df = pd.DataFrame({
                    'time': time_array,
                    'value': values,
                    'replicate': i
                })
                df_list.append(df)
            if df_list:
                result_df = pd.concat(df_list, ignore_index=True)
                result_df['model'] = model.name
                if agg is not None:
                    return self._apply_aggregation(result_df, agg, ctx=_ctx)
                return self._finalize_result(result_df)
            return pd.DataFrame()

        df_list = []
        for replicate, data in enumerate(self.replicates):
            df = data.fluorescence(formula=formula,
                                   time=time,
                                   normalize=normalize,
                                   after_bleach=after_bleach,
                                   norm_range=norm_range,
                                   model=model,
                                   loss=loss).reset_index()
            df['replicate'] = replicate
            df_list.append(df)
        if df_list:
            result_df = pd.concat(df_list, ignore_index=True)
            if model is not None:
                result_df['model'] = model.name
            else:
                result_df['model'] = 'source'
            if agg is not None:
                return self._apply_aggregation(result_df, agg, ctx=_ctx)
            return self._finalize_result(result_df)

    def time_range(self, after_bleach=True):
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
