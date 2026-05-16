import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import seaborn as sns


def plot_metrics(comparison):
    """Dashboard for visual comparison of evaluation metrics."""
    metrics_df = comparison.metrics()

    fig, axes = plt.subplots(2, 4, figsize=(18, 8))
    ax_flat = axes.flat

    sns.barplot(data=metrics_df, x='Akaike_Weight', y='model',
                ax=ax_flat[0], palette='viridis', orient='h', hue='model', legend=False)
    ax_flat[0].set_title('Akaike Weight (Higher is better)')
    ax_flat[0].set_xlabel('Probability')
    ax_flat[0].set_ylabel('')

    sns.barplot(data=metrics_df, x='AIC', y='model',
                ax=ax_flat[1], palette='rocket', orient='h', hue='model', legend=False)
    ax_flat[1].set_title('AIC (Lower is better)')
    ax_flat[1].set_xlabel('Score')
    ax_flat[1].set_ylabel('')

    sns.barplot(data=metrics_df, x='BIC', y='model',
                ax=ax_flat[2], palette='rocket', orient='h', hue='model', legend=False)
    ax_flat[2].set_title('BIC (Lower is better)')
    ax_flat[2].set_xlabel('Score')
    ax_flat[2].set_ylabel('')

    sns.barplot(data=metrics_df, x='R2', y='model',
                ax=ax_flat[3], palette='mako', orient='h', hue='model', legend=False)
    ax_flat[3].set_xlim(max(0, metrics_df['R2'].min() - 0.05), 1.0)
    ax_flat[3].set_title('R-Squared (Variance Explained)')
    ax_flat[3].set_xlabel('R2')
    ax_flat[3].set_ylabel('')

    sns.barplot(data=metrics_df, x='DW', y='model',
                ax=ax_flat[4], palette='magma', orient='h', hue='model', legend=False)
    ax_flat[4].axvline(2.0, color='red', linestyle='--',
                       alpha=0.5, label='Ideal')
    ax_flat[4].set_title('Durbin-Watson (Ideal ≈ 2.0)')
    ax_flat[4].set_xlabel('DW Statistic')
    ax_flat[4].set_ylabel('')
    ax_flat[4].legend(loc='lower right')

    sns.barplot(data=metrics_df, x='MAE (mean)', y='model',
                ax=ax_flat[5], palette='crest', orient='h', hue='model', legend=False)
    ax_flat[5].set_title('Mean Absolute Error (Lower is better)')
    ax_flat[5].set_xlabel('MAE')
    ax_flat[5].set_ylabel('')

    sns.barplot(data=metrics_df, x='MSE', y='model',
                ax=ax_flat[6], palette='crest', orient='h', hue='model', legend=False)
    ax_flat[6].set_title('Mean Squared Error (Lower is better)')
    ax_flat[6].set_xlabel('MSE')
    ax_flat[6].set_ylabel('')

    fig.delaxes(ax_flat[7])

    plt.suptitle(
        f'Model Evaluation Metrics - {comparison.dataset.name}', y=1.02, fontsize=16, fontweight='bold')
    plt.tight_layout()
    plt.show()


def plot_fits(comparison, normalize=True, after_bleach=True):
    """Visual representation of the raw data vs fitted curves."""
    raw_df = comparison.dataset.fluorescence(
        formula=comparison.formula, normalize=normalize, after_bleach=after_bleach)
    time_grid = comparison.dataset.time_grid(after_bleach=after_bleach, size=150)

    names = comparison.model_names
    df_list = []
    for model in comparison.models:
        fitted_df = comparison.dataset.fluorescence(
            formula=comparison.formula, time=time_grid,
            normalize=normalize, after_bleach=after_bleach,
            model=model, loss=comparison.loss)
        fitted_df['model'] = names[model.id]
        df_list.append(fitted_df)

    all_fits = pd.concat(df_list, ignore_index=True)

    col_wrap = min(3, len(comparison.models))
    g = sns.FacetGrid(all_fits, col="model",
                      col_wrap=col_wrap, height=4, aspect=1.2)

    def plot_raw(*args, **kwargs):
        ax = plt.gca()
        ax.scatter(raw_df['time'], raw_df['value'],
                   color='gray', alpha=0.3, s=15, zorder=1)

    g.map(plot_raw)
    g.map_dataframe(sns.lineplot, x="time", y="value", hue="model",
                    palette="husl", linewidth=3, zorder=2, errorbar=None)

    lbl_y = "Normalized Fluorescence" if normalize else "Fluorescence"
    g.set_axis_labels("Time", lbl_y)
    g.set_titles(col_template="{col_name}")
    g.fig.subplots_adjust(top=0.88)
    g.fig.suptitle(
        f"Fitted Curves vs Experimental Data - {comparison.dataset.name}", fontsize=16)

    plt.show()


def plot_parameter_search(search):
    """Grafica la curva experimental promediada contra la curva de predicción hallada.

    Muestra los datos raw de todas las réplicas como fondo y los parámetros
    encontrados en una caja de texto.
    """
    if search.best_params is None:
        raise ValueError(
            "Primero debes invocar el método run() para hallar los parámetros.")

    fun = search.model.function()
    keys = search.keys

    # Reconstruir x vector (con alpha)
    x_vector = [search.best_alpha] + [search.best_params[k]
                                      for k in keys[1:]]
    y_pred = fun(search.time, x=x_vector)

    plt.figure(figsize=(8, 5))

    # Datos experimentales raw en el fondo
    sns.scatterplot(x='time', y='value', data=search.raw_data,
                    color='lightgray', alpha=0.3, s=15, edgecolor=None,
                    label="Datos Crudos (Todas las Réplicas)")

    # Curva experimental promedio
    plt.plot(search.time, search.fluorescence, 'ko',
             markersize=4, label="Promedio Experimental")

    # Curva ajustada
    plt.plot(search.time, y_pred, 'r-', linewidth=2.5,
             label=f"Ajuste Inicial {search.model.name} (Loss: {search.loss})")

    plt.title(
        f"Búsqueda de Parámetros Iniciales: {search.model.name}")
    plt.xlabel("Time")
    plt.ylabel("Normalized Fluorescence")

    # Añadir caja de texto con parámetros hallados
    param_str = f"$\\alpha$ = {search.best_alpha:.3f}\n" + \
        "\n".join([f"{k} = {v:.3f}" for k, v in search.best_params.items()])

    plt.gca().text(0.95, 0.05, param_str, transform=plt.gca().transAxes,
                   fontsize=10, verticalalignment='bottom', horizontalalignment='right',
                   bbox=dict(boxstyle='round', facecolor='white', alpha=0.8))

    plt.legend()
    plt.tight_layout()
    plt.show()
