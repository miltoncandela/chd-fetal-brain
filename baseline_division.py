import pandas as pd
from sklearn.linear_model import LogisticRegression
from sklearn.metrics import accuracy_score, f1_score
from sklearn.svm import LinearSVC
from sklearn.feature_selection import mutual_info_classif
from sklearn.neighbors import KNeighborsClassifier
from sklearn.tree import DecisionTreeClassifier
from sklearn.svm import SVC
from sklearn.ensemble import RandomForestClassifier, ExtraTreesClassifier, GradientBoostingClassifier
import numpy as np
from sklearn.decomposition import PCA
import warnings
# from sklearn.model_selection import train_test_split
from sklearn.model_selection import KFold, StratifiedKFold

# Filter out all warnings
warnings.filterwarnings("ignore")

df = pd.read_csv('data_dPC10.csv')
df = df.drop(df[df.Class == 'Placenta'].index, axis=0).reset_index(drop=True)
y = df.pop('Class')
map_dict = {'Control': 0, 'Case': 1, 'dHCP': 0}
y = [map_dict[x] for x in y]


def obtain_accuracies(x_tra, x_tes, y_tra, y_tes, type_metric='accuracy'):
      l = []

      def calc_metric(y_true, y_pred):
          if type_metric == 'accuracy':
              return accuracy_score(y_true, y_pred)
          elif type_metric == 'f1-score':
              return f1_score(y_true, y_pred, average='macro')

      model = LogisticRegression(max_iter=1000).fit(x_tra, y_tra)
      l.append(calc_metric(y_tes, model.predict(x_tes)))

      model = LinearSVC(C=1, random_state=50).fit(x_tra, y_tra)
      # model = LinearSVC(C=1, random_state=50, class_weight={0: np.mean(y), 1: 1 - np.mean(y)}).fit(x, y)
      l.append(calc_metric(y_tes, model.predict(x_tes)))

      model = SVC(kernel='rbf', random_state=50).fit(x_tra, y_tra)
      l.append(calc_metric(y_tes, model.predict(x_tes)))

      model = DecisionTreeClassifier(random_state=50, max_depth=3).fit(x_tra, y_tra)
      l.append(calc_metric(y_tes, model.predict(x_tes)))

      model = KNeighborsClassifier(n_neighbors=3).fit(x_tra, y_tra)
      l.append(calc_metric(y_tes, model.predict(x_tes)))

      model = RandomForestClassifier(random_state=1).fit(x_tra, y_tra)
      l.append(calc_metric(y_tes, model.predict(x_tes)))

      model = GradientBoostingClassifier(random_state=1).fit(x_tra, y_tra)
      l.append(calc_metric(y_tes, model.predict(x_tes)))

      model = ExtraTreesClassifier(random_state=1).fit(x_tra, y_tra)
      l.append(calc_metric(y_tes, model.predict(x_tes)))

      return l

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
# x_Raw Non-adjusted          [18]
# x_Adj Adjusted              [18]
# x_NAd Non-linear adjusted   [18 + 100 = 118]
# x_Boo Boosted combined      [18 + 100 + 6647 + 13806 = 20571]

# x_PCR PCA non-adjusted
# x_PCA PCA adjusted
# x_PCN PCA non-linear
# x_PCB PCA boosted combined

# # x_GA GA

df = pd.DataFrame(columns=['Fold', 'Data', 'Features', 'Metric', 'LR', 'LSVC', 'RSVC', 'DT', 'kNN', 'RF', 'XGB', 'ET'])

data_dict = {'Raw': 'data_dPC10',
             'Adj': 'data_dPC10_GW_norm',
             'NAd': 'data_dPC10_GW_comb_boost_norm',
             'Boo': 'data_dPC10_GW_comb_boost_norm',
             'BoS': 'data_dPC10_GW_comb_boost_norm'}

# x_data = pd.read_csv('{}.csv'.format(data_dict['Boo'])).drop(['Subject', 'GW', 'Class'], axis=1)
# df_chd = x_data.iloc[y[y == 'Case'].index, :]
# df_tid = x_data.iloc[y[y == 'Control'].index, :]
# s = pd.Series([(intra_class_closeness(df_chd, feature) + intra_class_closeness(df_tid, feature))/2 for feature in x_data.columns], index=x_data.columns).sort_values(ascending=True)
# s.to_csv('intraclass_features.csv')
# exit()

# s = pd.read_csv('intraclass_features.csv', index_col=0).squeeze()

n_fold = 10
eta = 50

for data_name in data_dict.keys():
    x_data = pd.read_csv('{}.csv'.format(data_dict[data_name])).drop(['Subject'], axis=1)
    x_data = x_data.drop(x_data[x_data.Class == 'Placenta'].index, axis=0)
    l_ga = x_data.pop('GW')
    l_ga = [np.round(x) for x in l_ga]
    x_data = x_data.drop('Class', axis=1)

    if data_name == 'Raw':
        continue

    non_required = ['VolIn', 'Area', 'Inta']
    base_features = [feature for feature in x_data.columns if sum([sequence in feature for sequence in non_required]) == 0]
    x_data = x_data.loc[:, base_features]

    if data_name in ['Raw', 'Adj']:
        non_required = ['-M-', '-D-', 'Quad', 'Cube', 'Inve', 'Loga', 'Inte', 'Diff', 'Inta']
        base_features = [feature for feature in x_data.columns if sum([sequence in feature for sequence in non_required]) == 0]
        x_data = x_data.loc[:, base_features]
    elif data_name in ['NAd']:
        # print(data_name)
        non_required = ['-M-', '-D-']
        base_features = [feature for feature in x_data.columns if sum([sequence in feature for sequence in non_required]) == 0]
        x_data = x_data.loc[:, base_features]

    kf = KFold(n_splits=n_fold, random_state=1, shuffle=True)
    skf = StratifiedKFold(n_splits=n_fold, random_state=1, shuffle=True)

    for fold_idx, (train_idx, test_idx) in enumerate(kf.split(x_data)):
    # for fold_idx, (train_idx, test_idx) in enumerate(skf.split(x_data, l_ga)):
        x_train, x_test = x_data.iloc[train_idx, :], x_data.iloc[test_idx, :]
        y_train, y_test = np.array(y)[train_idx], np.array(y)[test_idx]

        # print(x_train.shape[0], x_test.shape[0])
        # print(len(y_train), len(y_test))

        # x_train, x_test, y_train, y_test = train_test_split(x_data, y, random_state=10)

        s = pd.Series(data=RandomForestClassifier(random_state=1).fit(x_train, y_train).feature_importances_,
                      index=x_train.columns).sort_values(ascending=False)

        if data_name == 'Adj':
            print(s)
            continue
        elif data_name != 'Adj':
            exit()

        if data_name == 'BoS':
            while len(s.index) > eta:
                s = pd.Series(RandomForestClassifier(random_state=1).fit(x_train.loc[:, s.index[:(len(s) - eta)]],
                                                                         y_train).feature_importances_,
                              index=x_train.loc[:, s.index[:(len(s) - eta)]].columns).sort_values(ascending=False)
            x_train = x_train.loc[:, s.index[:eta]]
            x_test = x_test.loc[:, s.index[:eta]]

        # df_chd = x_data.iloc[y[y == 'Case'].index, :]
        # df_tid = x_data.iloc[y[y == 'Control'].index, :]
        # s = pd.Series([inter_class_separability(df_chd, df_tid, feature) for feature in x_data.columns],
        #               index=x_data.columns).sort_values(ascending=True)

        for n_features in range(2, 50, 2):
            # print(list(s.index[:n_features]))
            if n_features > len(s):
                x = x_train
                x2 = x_test
            else:
                x = x_train.loc[:, s.index[:n_features]]
                x2 = x_test.loc[:, s.index[:n_features]]

            for metric in ['accuracy', 'f1-score']:
                df = pd.concat([df, pd.DataFrame(dict(zip(df.columns,
                                                          [fold_idx, data_name, n_features, metric] + obtain_accuracies(x, x2, y_train, y_test, metric))),
                                                 index=[df.shape[0]])], axis=0)

print(df)

df.to_csv('accuracy_results_dPC10_all_RF_kf10.csv', index_label=False)

exit()

n_features = 10

# Transform the data to its principal components
pca = PCA(n_components=n_features, random_state=50).fit(x.T)
print(x.shape)
# x_PC = pca.transform(x)
# print(x_PC.shape)
x_PC = pca.components_.T
# print(pca.components_)

x_BF = x.iloc[:, :118]
s = pd.Series(data=mutual_info_classif(x_BF, y), index=x_BF.columns).sort_values(ascending=False)
# s = pd.Series(RandomForestClassifier(random_state=1).fit(x_BF, y).feature_importances_, index=x_BF.columns).sort_values(ascending=False)
x_BF = x_BF.loc[:, s.index[:n_features]]
print(s)

# s = pd.Series(np.mean(LogisticRegression(max_iter=5000).fit(x, y).coef_, axis=0), index=x.columns).sort_values(ascending=False)
# s = pd.Series(mutual_info_classif(x, y), index=x.columns).sort_values(ascending=False)

s = pd.Series(RandomForestClassifier(random_state=1).fit(x, y).feature_importances_, index=x.columns).sort_values(ascending=False)
while len(s.index) > 50:
      s = pd.Series(RandomForestClassifier(random_state=1).fit(x.loc[:, s.index[:(len(s) - 50)]], y).feature_importances_,
                   index=x.loc[:, s.index[:(len(s) - 50)]].columns).sort_values(ascending=False)

# s = pd.Series(data=abs(SVC(random_state=1, kernel='linear').fit(x, y).coef_[0]),index= x.columns).sort_values(ascending=False)
# s = pd.Series(data=mutual_info_classif(x, y), index=x.columns).sort_values(ascending=False)
# s = pd.Series(data=mutual_info_classif(x.loc[:, s.index[s > 0.10]], y), index=x.loc[:, s.index[s > 0.10]].columns).sort_values(ascending=False)

print(s)
print()

x_RE = x.loc[:, s.index[:n_features]]
x_GA = x.loc[:, ['VolCP_L-D-VolIn_L', 'VolCP_L-D-VolCP_R']]

# VolCP_L-M-Depth_R  0.039542  0.143687  0.133508
# VolCP_L-D-VolIn_L  0.038288  0.102502  0.097146
# VolCP_L-D-VolCP_R  0.034385  0.079972  0.073836
# Depth_R-M-aMC_R

# x_GA = x.loc[:, s.index[:n_features]]
# x_GA = x.loc[:, ['VolIn_Avg-D-GI_L', 'VolIn_L-M-Depth_R', 'VolCP_L-D-Depth_Avg', 'VolCP_L-D-VolIn_L',
#                  'VolIn_L-M-VolIn_R', 'VolCP_L-D-GI_R', 'VolCP_Avg-D-GI_R', 'VolIn_Avg-D-Depth_Avg']]
# x_GA = x_GA.iloc[:, :n_features]

# x_GA = x.loc[:, ['VolCP_R-D-VolIn_R', 'Depth_Avg-M-aMC_Avg']] # Non-norm
# x_GA = x.loc[:, ['VolCP_R-D-Area_R', 'GI_L-D-VolCP_Avg']] # Norm

