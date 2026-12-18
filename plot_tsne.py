import numpy as np
from sklearn.manifold import TSNE
import matplotlib.pyplot as plt
import pandas as pd
import matplotlib.patches as mpatches

x_data = pd.read_csv('{}.csv'.format('data_dPC10_GW_norm')).drop(['Subject'], axis=1)
x_data = x_data.drop(x_data[x_data.Class == 'Placenta'].index, axis=0)
y = x_data.pop('Class')
x_data = x_data.loc[:, ['VolCP_R', 'VolCP_L', 'VolCP_Avg', 'aMC_R', 'Depth_R', 'aMC_Avg']]

# Initialize the t-SNE model
tsne = TSNE(n_components=2, random_state=42)

# Fit the model to your data
X_embedded = tsne.fit_transform(x_data)

colors = ['#1f77b4', '#ff7f0e', '#2ca02c']
classes = ['dHCP', 'Control', 'Case']
class_to_colors = dict(zip(classes, colors))
labels = [class_to_colors[x] for x in y]

for i, label in enumerate(classes):
    mask = y == label
    plt.scatter(X_embedded[mask, 0], X_embedded[mask, 1], color=colors[i], label=label, marker='.')

# Create legend
legend_handles = [mpatches.Patch(color=colors[i], label=label) for i, label in enumerate(classes)]
plt.legend(handles=legend_handles, loc='upper left')

plt.title('t-SNE Visualization')
plt.xlabel('t-SNE Dimension 1')
plt.ylabel('t-SNE Dimension 2')
plt.show()