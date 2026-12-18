import copy
import pandas as pd
import numpy as np
from sklearn.preprocessing import MinMaxScaler

def feature_generation(df):
    """
    This function creates a variety of combined features using the provided features, it is only used in EEG and PPG
    features, because they are non-normalized and will further be normalized, and so their range varies between 0 and 1.

    :param pd.DataFrame df: Non-normalized DataFrame with continuous values, from PPG and EEG.
    :return pd.DataFrame: Returns a pandas Dataframe with combined features in addition to the previous features.
    """

    # The following variables are created:
    # df_features would be our pandas DataFrame where the normal and combined features are placed.
    # Epsilon is a constant to avoid dividing by 0.
    # Names and combinations would track the names of the combined features created.
    df = df.astype('float32')
    df = pd.DataFrame(MinMaxScaler().fit_transform(df), columns=df.columns)
    df_features = copy.deepcopy(df)
    print(df_features.shape)
    # epsilon = 0.000001
    epsilon = 1 # due to minmaxscaling
    names = list(df_features.columns)
    combinations = []

    # The following for loop creates a set of combined features based on the spectral signals that were generated.
    # It iterates over all the features on a separate DataFrame, and it applies a function. The result is further
    # saved on a column with the following encoding:

    # Name_i-I : Inverse on ith feature
    # Name_i-L : Logarithm on ith feature
    # Name_i-M-Name_j : Multiplication of ith feature with feature jth
    # Name_i-D-Name_j : Division of ith feature with feature jth

    # A small number on the form of a epsilon is being used to avoid NANs because some functions are 0 sensitive,
    # such as the natural logarithm and the division by 0. Moreover, a separate list "combinations" is used to keep
    # track the combinations of ith and jth features, and so not to generate duplicate features when multiplying
    # ith feature with jth feature and vice versa (as they are the same number).
    for i in range(len(df.columns)):
        # names.append(df.columns[i] + '-I')
        # df_features = pd.concat([df_features, np.divide(np.ones(df.shape[0]), df.loc[:, df.columns[i]])],
        #                         axis=1, ignore_index=True)

        # names.append(df.columns[i] + '-L')
        # df_features = pd.concat([df_features, pd.Series(np.log(np.abs(np.array(df.loc[:, df.columns[i]])) + 1))],
        #                         axis=1, ignore_index=True)

        for j in range(len(df.columns)):
            if i != j:
                current_combination = str(i) + str(j)
                if current_combination not in combinations:
                    combinations.append(current_combination)
                    combinations.append(str(j) + str(i))
                    names.append(df.columns[i] + '-M-' + df.columns[j])
                    df_features = pd.concat([df_features,
                                             np.multiply(df.loc[:, df.columns[i]], df.loc[:, df.columns[j]])],
                                            axis=1, ignore_index=True)
                names.append(df.columns[i] + '-D-' + df.columns[j])
                df_features = pd.concat([df_features,
                                         pd.Series(np.divide(df.loc[:, df.columns[i]],
                                                             np.array(df.loc[:, df.columns[j]]) + epsilon))],
                                        axis=1, ignore_index=True)

    # The generated feature names are placed, infinity values from columns are removed, and the DF is returned.
    df_features.columns = names
    print(df_features.shape)
    df_features = df_features.replace([np.inf, -np.inf], np.nan).dropna(axis='columns', how='any')
    print(df_features.shape)
    return df_features


df = pd.read_csv('data_dPC10_GW_norm.csv')
print(df.shape)

for side in ['L', 'R', 'Avg']:
    for feature in ['VolIn', 'VolCP', 'Area', 'Depth', 'aMC', 'GI']:
        df['Quad_' + feature + '_' + side] = df[feature + '_' + side]**2
        df['Cube_' + feature + '_' + side] = df[feature + '_' + side]**3
        df['Inve_' + feature + '_' + side] = 1 / (df[feature + '_' + side] + 1)
        df['Loga_' + feature + '_' + side] = np.log(np.abs(df[feature + '_' + side]) + 1)

        if side in ['L', 'R']:
            other_side = 'R' if side == 'L' else 'L'
            df['Inte_' + feature + '_' + side + other_side] = df[feature + '_' + side] / (df[feature + '_' + other_side] + 1)
            df['Diff_' + feature + '_' + side + other_side] = df[feature + '_' + side] - df[feature + '_' + other_side]
            # df['ADiff' + feature] = abs(df[feature + '_' + side] - df[feature + '_' + other_side])
            # df['SDiff' + feature] = (df[feature + '_' + side] - df[feature + '_' + other_side])**2

            if feature[:3] == 'Vol':
                other_feature = 'VolIn' if feature == 'VolCP' else 'VolCP'
                df['Inta_' + feature + '_' + side] = df[feature + '_' + side] / (df[other_feature + '_' + side] + 1)

print(df.shape)
# df['VolIn_Avg'] = (df['VolIn_L'] + df['VolIn_R'])/2
# df['VolCP_Avg'] = (df['VolCP_L'] + df['VolCP_R'])/2
# df['Area_Avg'] = (df['Area_L'] + df['Area_R'])/2
# df['Depth_Avg'] = (df['Depth_L'] + df['Depth_R'])/2
# df['aMC_Avg'] = (df['aMC_L'] + df['aMC_R'])/2
df_info = df[['Subject', 'GW', 'Class']]

df = pd.concat([feature_generation(df.drop(['Subject', 'GW', 'Class'], axis=1)), df_info], axis=1)
# exit()
df.to_csv('data_dPC10_GW_comb_boost_norm.csv', index=False)
print(df)