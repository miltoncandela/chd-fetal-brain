from shap import TreeExplainer, summary_plot
import pandas as pd
from sklearn.ensemble import RandomForestClassifier
from sklearn.model_selection import train_test_split
from sklearn import metrics
import matplotlib.pyplot as plt
import seaborn as sns
import numpy as np

# df = pd.read_csv('data_dPC10_GW_comb_boost_norm.csv').drop(['Subject', 'GW'], axis=1)
df = pd.read_csv('data_dPC10_GW_comb_boost_norm.csv').drop(['Subject', 'GW'], axis=1)
df = df.drop(df[df.Class == 'Placenta'].index, axis=0).reset_index(drop=True)

y = df['Class']
x = df.drop('Class', axis=1)
map_dict = {'Control': 0, 'Case': 1, 'dHCP': 0}
# y = [map_dict[x] for x in y]

# non_required = ['VolIn', 'Area', 'Inta', 'R', 'L']
# base_features = [feature for feature in x.columns if sum([sequence in feature for sequence in non_required]) == 0]
# x = x.loc[:, base_features]

# x = x.iloc[:, :118]

# n_features = 5
# s = pd.Series(data=RandomForestClassifier(random_state=1).fit(x, y).feature_importances_, index=x.columns).sort_values(
#     ascending=False)
# x = x.loc[:, s.index[:n_features]]
# print(x.shape)

# x_BF = x.iloc[:, :32]

def euclidean_distance(x, y):
    return np.sqrt((x - y) ** 2)
def inter_class_separability(class_1_df, class_2_df, feature):
    total_distance = 0
    for _, row_1 in class_1_df.iterrows():
        for _, row_2 in class_2_df.iterrows():
            total_distance += euclidean_distance(row_1[feature], row_2[feature])
    return total_distance / (len(class_1_df) * len(class_2_df))
def intra_class_closeness(class_df, feature):
    total_distance = 0
    pair_count = 0
    for i, row_i in class_df.iterrows():
        for j, row_j in class_df.iterrows():
            if i != j:
                total_distance += euclidean_distance(row_i[feature], row_j[feature])
                pair_count += 1
    return total_distance / pair_count

# x_data = pd.read_csv('{}.csv'.format(data_dict['Boo'])).drop(['Subject', 'GW', 'Class'], axis=1)
df_control = x.iloc[y[y == 'Control'].index, :]
df_case = x.iloc[y[y == 'Case'].index, :]
df_dhcp = x.iloc[y[y == 'dHCP'].index, :]
lamb = 0.5
s = pd.Series([inter_class_separability(df_control, df_case, feature)*lamb + (1/inter_class_separability(df_control, df_dhcp, feature))*(1-lamb) for feature in x.columns], index=x.columns).sort_values(ascending=True)
print(s)
# s.to_csv('intraclass_features.csv')
# exit()

# s = pd.read_csv('intraclass_features.csv', index_col=0).squeeze()

# s = pd.Series(RandomForestClassifier(random_state=1).fit(x, y).feature_importances_, index=x.columns).sort_values(ascending=False)
# non_required = ['VolIn', 'Area', 'Inta', 'R', 'L']
# base_features = [feature for feature in s.index if sum([sequence in feature for sequence in non_required]) == 0]
# s = s.loc[base_features]
# while len(s.index) > 50:
#       s = pd.Series(RandomForestClassifier(random_state=1).fit(x.loc[:, s.index[:(len(s) - 50)]], y).feature_importances_,
#                    index=x.loc[:, s.index[:(len(s) - 50)]].columns).sort_values(ascending=False)
#       print(len(s.index))

# x_BF = x.loc[:, s.index[:5]]

df = df.loc[:, list(s.index[:5]) + ['Class']]

fig = plt.figure()
sns.pairplot(df, hue = 'Class', )
plt.savefig('seaborn_comb.png')
exit()

# x_BF = x
print(x_BF)

def generate_shap_plot(x, y, x2=None, y2=None):
    if x2 is None:
        x2 = x
        y2 = y

    # The rf model is trained using the X_train and y_train, and some of the best parameters are used in python.
    # rf = RandomForestClassifier(max_features=1, n_estimators=60, max_leaf_nodes=1300).fit(X_train, y_train)
    rf = RandomForestClassifier(random_state=1, n_estimators=32).fit(x, y)
    prediction = rf.predict(x2)

    # Some metrics are imported as sanity checks, in order to validate the effectiveness of the python-trained model.
    print(metrics.confusion_matrix(y2, prediction))
    print(metrics.accuracy_score(y2, prediction))

    # A SHapley Additive exPlanations summary plot is made, to observe the relation of the source and target variables
    shap_values = TreeExplainer(rf).shap_values(x2)

    fig = plt.figure()
    print(shap_values.shape)
    print(shap_values[:, :, 0].shape)
    summary_plot(shap_values[:, :, 0], x2)
    # plt.show()
    fig.savefig('SHAP.png', format='png', dpi=150, bbox_inches="tight")


generate_shap_plot(x_BF, y)
