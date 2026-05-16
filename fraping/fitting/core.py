import warnings

import numpy as np
import pandas as pd
from scipy.optimize import differential_evolution

from ..data import FRAPDataset
from ..models import RecoveryModel


class ModelComparison:
    """Comparative evaluation of recovery models on a FRAP dataset.

    Uses a fluent interface for incremental configuration::

        comparison = (ModelComparison()
                      .set_dataset(dataset)
                      .add_model(model_a, model_b))
        df = comparison.metrics()
    """

    def __init__(self, formula='(ra - ba) / ca', loss='log1p'):
        self._dataset = None
        self._models = []
        self._seen_ids = set()
        self.formula = formula
        self.loss = loss
        self._metrics_df = None

    def set_dataset(self, dataset: FRAPDataset) -> 'ModelComparison':
        """Establece el dataset de trabajo."""
        self._dataset = dataset
        self._metrics_df = None
        return self

    def add_model(self, *models) -> 'ModelComparison':
        """Añade uno o más modelos a la lista de comparación. 
        
        Acepta instancias de RecoveryModel o subclases (se instancian automáticamente).
        Verifica que el nombre sea único y no sea 'source'.
        Duplicados exactos (por id) son ignorados.
        """
        for model in models:
            if isinstance(model, type) and issubclass(model, RecoveryModel):
                model = model()
                
            if model.name.lower() == 'source':
                raise ValueError("Model name cannot be 'source' (reserved for raw data label).")
                
            if any(m.name == model.name for m in self._models if m.id != model.id):
                raise ValueError(
                    f"Duplicate model name found: '{model.name}'. Add a suffix to the model to ensure uniqueness."
                )

            if model.id not in self._seen_ids:
                self._seen_ids.add(model.id)
                self._models.append(model)
                self._metrics_df = None
        return self

    @property
    def dataset(self):
        return self._dataset

    @property
    def models(self):
        return list(self._models)

    @property
    def model_names(self):
        """Build display names using model names (guaranteed unique by add_model)."""
        return {m.id: m.name for m in self._models}

    def __str__(self):
        dataset_name = self._dataset.name if self._dataset else 'None'
        return (
            f"ModelComparison("
            f"dataset='{dataset_name}', "
            f"models={len(self._models)}, "
            f"formula='{self.formula}', "
            f"loss='{self.loss}')"
        )

    def __repr__(self):
        return self.__str__()

    def metrics(self, rank: bool = True) -> pd.DataFrame:
        """Ejecuta los ajustes pendientes y devuelve la tabla comparativa.

        Los resultados se cachean hasta que la configuración cambie.
        
        Args:
            rank: Si es True (por defecto), ordena los modelos por AIC (mejor a peor).
                  Si es False, preserva el orden en que fueron añadidos.
        """
        if self._metrics_df is not None:
            if rank:
                return self._metrics_df.sort_values(by='AIC').reset_index(drop=True)
            return self._metrics_df

        if self._dataset is None:
            raise ValueError("No dataset configured. Use set_dataset() first.")
        if not self._models:
            raise ValueError("No models configured. Use add_model() first.")

        names = self.model_names
        results = []
        for model in self._models:
            df = self._dataset.fitted_model(
                model=model, formula=self.formula, loss=self.loss)
            success_rate = df['converged'].mean()

            mean_mae = df['metrics'].apply(lambda x: x['MAE']).mean()
            std_mae = df['metrics'].apply(lambda x: x['MAE']).std()
            mean_mse = df['metrics'].apply(lambda x: x['MSE']).mean()
            mean_r2 = df['metrics'].apply(lambda x: x['R2']).mean()
            mean_aic = df['metrics'].apply(lambda x: x['AIC']).mean()
            mean_bic = df['metrics'].apply(lambda x: x['BIC']).mean()
            mean_dw = df['metrics'].apply(lambda x: x['DW']).mean()

            results.append({
                'model': names[model.id],
                'method': model.method,
                'success_rate': success_rate,
                'replicates': len(self._dataset.replicates),
                'MAE (mean)': mean_mae,
                'MAE (std)': std_mae,
                'MSE': mean_mse,
                'R2': mean_r2,
                'AIC': mean_aic,
                'BIC': mean_bic,
                'DW': mean_dw
            })

        if results:
            result_df = pd.DataFrame(results)
            delta_aic = result_df['AIC'] - result_df['AIC'].min()
            rel_lik = np.exp(-0.5 * delta_aic)
            result_df['Akaike_Weight'] = rel_lik / rel_lik.sum()
            
            # Guardamos la versión sin ordenar en el cache para poder recuperarla luego
            self._metrics_df = result_df
            
            if rank:
                return result_df.sort_values(by='AIC').reset_index(drop=True)
            return result_df
        return pd.DataFrame()


class InitialParameterSearch:
    """Búsqueda global de parámetros iniciales mediante differential evolution.

    Soporta múltiples datasets cuya información se consolida mediante
    promediado de curvas (KISS). Usa una interfaz fluida::

        search = (InitialParameterSearch()
                  .set_model(Gamma)
                  .add_dataset(dataset_a, dataset_b))
        params = search.run()
    """

    def __init__(self, search_bounds=None, formula='(ra - ba) / ca', loss='log1p'):
        self._model = None
        self._datasets = []
        self.formula = formula
        self.loss = loss
        self.search_bounds = search_bounds or {}

        # Results (populated after run())
        self.best_params = None
        self.best_alpha = None
        self.metrics = None
        self.statistics = None
        self.success = False
        self.message = ""

        # Internal consolidated data (populated lazily)
        self._time = None
        self._fluorescence = None
        self._raw_data = None
        self._keys = None

    def set_model(self, model) -> 'InitialParameterSearch':
        """Establece el modelo para el cual se buscan parámetros.

        Acepta una instancia de RecoveryModel o una subclase (se instancia automáticamente).
        """
        if isinstance(model, type) and issubclass(model, RecoveryModel):
            self._model = model()
        else:
            self._model = model
        return self

    def add_dataset(self, *datasets) -> 'InitialParameterSearch':
        """Añade uno o más datasets a la bolsa de datos para consolidación."""
        for dataset in datasets:
            self._datasets.append(dataset)
            
        # Reset consolidated data on new datasets
        self._time = None
        self._fluorescence = None
        self._raw_data = None
        return self

    @property
    def model(self):
        return self._model

    @property
    def time(self):
        if self._time is None:
            self._consolidate()
        return self._time

    @property
    def fluorescence(self):
        if self._fluorescence is None:
            self._consolidate()
        return self._fluorescence

    @property
    def raw_data(self):
        if self._raw_data is None:
            self._consolidate()
        return self._raw_data

    @property
    def keys(self):
        if self._model is None:
            raise ValueError("No model configured. Use set_model() first.")
        return ['alpha'] + list(self._model.param_keys)

    def __str__(self):
        model_name = self._model.name if self._model else 'None'
        return (
            f"InitialParameterSearch("
            f"model='{model_name}', "
            f"datasets={len(self._datasets)}, "
            f"formula='{self.formula}', "
            f"loss='{self.loss}')"
        )

    def __repr__(self):
        return self.__str__()

    def _consolidate(self):
        """Consolidate all registered datasets into a single averaged curve."""
        if not self._datasets:
            raise ValueError("No datasets configured. Use add_dataset() first.")

        all_dfs = []
        for d in self._datasets:
            if hasattr(d, 'replicates'):
                df = d.fluorescence(formula=self.formula,
                                    normalize=True, after_bleach=True)
                all_dfs.append(df[['time', 'value']])
            else:
                serie = d.fluorescence(
                    formula=self.formula, normalize=True, after_bleach=True)
                df = serie.reset_index()
                all_dfs.append(df[['time', 'value']])

        combined_df = pd.concat(all_dfs, ignore_index=True)
        self._raw_data = combined_df

        mean_curve = combined_df.groupby(
            'time')['value'].mean().sort_index()
        self._time = mean_curve.index.to_numpy()
        self._fluorescence = mean_curve.values

    def _build_bounds(self):
        """Build optimization bounds from model defaults and user overrides."""
        keys = self.keys
        opt_bounds = []

        for i, k in enumerate(keys):
            if k in self.search_bounds:
                opt_bounds.append(self.search_bounds[k])
            else:
                bound = self._model.bounds_list[i]
                low, high = bound
                if low is None:
                    low = 1e-5
                if high is None:
                    high = 2000.0
                opt_bounds.append((low, high))

        return keys, opt_bounds

    def run(self, popsize=15, maxiter=50, n_runs=5) -> dict:
        """Ejecuta la búsqueda sobre todos los datos acumulados.

        Corre el optimizador n_runs veces y conserva el mejor resultado.
        Retorna un dict de los mejores parámetros (sin alpha).
        """
        if self._model is None:
            raise ValueError("No model configured. Use set_model() first.")
        if not self._datasets:
            raise ValueError("No datasets configured. Use add_dataset() first.")

        # Ensure data is consolidated
        if self._time is None:
            self._consolidate()

        keys, opt_bounds = self._build_bounds()
        fun = self._model.function()
        time = self._time
        fluorescence = self._fluorescence
        loss = self.loss

        def error_func(x):
            y_pred = fun(time, x=x)
            dif = y_pred - fluorescence
            if loss == 'L1':
                return np.sum(np.abs(dif))
            else:
                return np.log1p(dif * dif).sum()

        all_results = []
        best_fun_value = np.inf
        best_x = None
        best_result = None

        for _ in range(n_runs):
            result = differential_evolution(error_func, bounds=opt_bounds,
                                            strategy='best1bin',
                                            popsize=popsize, maxiter=maxiter,
                                            tol=0.01)
            all_results.append(result.x)

            if result.fun < best_fun_value:
                best_fun_value = result.fun
                best_x = result.x
                best_result = result

        self.success = best_result.success
        self.message = best_result.message

        if not self.success:
            warnings.warn(
                f"InitialParameterSearch advierte convergencia parcial "
                f"en la mejor corrida: {self.message}")

        # Statistics across all runs
        all_results_arr = np.array(all_results)
        self.statistics = pd.DataFrame({
            'mean': np.mean(all_results_arr, axis=0),
            'std': np.std(all_results_arr, axis=0),
            'min': np.min(all_results_arr, axis=0),
            'max': np.max(all_results_arr, axis=0),
            'best_run': best_x
        }, index=keys)

        # Metrics for the best run
        y_pred = fun(time, x=best_x)
        mae = np.mean(np.abs(y_pred - fluorescence))
        mse = np.mean((y_pred - fluorescence)**2)

        self.metrics = {'MAE': mae, 'MSE': mse, 'Lowest_Loss': best_fun_value}
        self.best_alpha = best_x[0]
        self.best_params = {k: v for k, v in zip(keys[1:], best_x[1:])}

        return self.best_params
