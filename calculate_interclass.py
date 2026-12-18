import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import seaborn as sns

# df = pd.read_csv('data_dPC10_GW_comb_boost_norm.csv').drop(['Subject', 'GW'], axis=1)
df = pd.read_csv('data_dPC10_GW_comb_boost_norm.csv').drop(['Subject', 'GW'], axis=1)
df = df.drop(df[df.Class == 'Placenta'].index, axis=0).reset_index(drop=True)

y = df['Class']

map_dict = {'Control': 0, 'Case': 1, 'dHCP': 0}

x = df.drop('Class', axis=1)
non_required = ['-M-', '-D-', 'Quad', 'Cube', 'Inve', 'Loga', 'Inte', 'Diff', 'Inta']
#base_features = [feature for feature in x.columns if sum([sequence in feature for sequence in non_required]) == 0]
#x = x.loc[:, base_features]

def write_meas():
    def euclidean_distance(x, y):
        return np.sqrt((x - y) ** 2)
    def inter_class_separability(class_1_df, class_2_df, feature):
        total_distance = 0
        for _, row_1 in class_1_df.iterrows():
            for _, row_2 in class_2_df.iterrows():
                total_distance += euclidean_distance(row_1[feature], row_2[feature])
        return total_distance / (len(class_1_df) * len(class_2_df))

    df_control = x.iloc[y[y == 'Control'].index, :]
    df_case = x.iloc[y[y == 'Case'].index, :]
    df_dhcp = x.iloc[y[y == 'dHCP'].index, :]

    s = pd.Series([inter_class_separability(df_case, df_dhcp, feature) for feature in x.columns], index=x.columns).sort_values(ascending=True)
    print(s)
    s.to_csv('intraclass_CasHCP.csv')


s_ConCas = pd.read_csv('intraclass_ConCas.csv', index_col=0)
s_CasHCP = pd.read_csv('intraclass_CasHCP.csv', index_col=0)
s_ConHCP = pd.read_csv('intraclass_ConHCP.csv', index_col=0)

#s_ConCas = s_ConCas.loc[base_features, :]
#s_CasHCP = s_CasHCP.loc[base_features, :]
#s_ConHCP = s_ConHCP.loc[base_features, :]

lamb1 = 0.01
lamb2 = 0.01
lamb3 = 0.99

s = pd.Series([1/(s_ConCas.loc[feature, :].values[0])*lamb1 + 1/(s_CasHCP.loc[feature, :].values[0])*lamb2 + s_ConHCP.loc[feature, :].values[0]*lamb3 for feature in x.columns], index=x.columns).sort_values(ascending=True)

df = df.loc[:, list(s.index[:5]) + ['Class']]

fig = plt.figure()
sns.pairplot(df, hue = 'Class', )
plt.savefig('seaborn_comb.png')
exit()

print(s)