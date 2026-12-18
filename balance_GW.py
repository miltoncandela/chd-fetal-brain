import pandas as pd
from random import seed, sample


def gen_features(df):
    df['VolIn_Avg'] = (df['VolIn_L'] + df['VolIn_R']) / 2
    df['VolCP_Avg'] = (df['VolCP_L'] + df['VolCP_R']) / 2
    df['Area_Avg'] = (df['Area_L'] + df['Area_R']) / 2
    df['Depth_Avg'] = (df['Depth_L'] + df['Depth_R']) / 2
    df['aMC_Avg'] = (df['aMC_L'] + df['aMC_R']) / 2
    return df


print('dC8 dataset construction')

df_dHCP = pd.read_csv('data_dHCP.csv', index_col=0)
df_dHCP = df_dHCP.rename(columns={'Protocol': 'Class'})
df_dHCP['Class'] = 'dHCP'
df_dHCP = gen_features(df_dHCP)

df_placenta = pd.read_csv('data_placenta.csv', index_col=0)
df_placenta = df_placenta.rename(columns={'Protocol': 'Class'})
df_placenta['Class'] = 'Placenta'
df_placenta = gen_features(df_placenta)

df = pd.concat([df_dHCP, df_placenta], axis=0)
df = df[(df.GW >= 28) & (df.GW <= 34)].reset_index(drop=True)
# df = df[(df.GW > 20)]
bins = [28, 29, 30, 31, 32, 33, 34]
df['GW_Cat'] = pd.cut(df.GW, bins, labels=[x for x in range(len(bins) - 1)])

s_dHCP = df.loc[df.Class == 'dHCP', 'GW_Cat'].value_counts().sort_index()
s_placenta = df.loc[df.Class == 'Placenta', 'GW_Cat'].value_counts().sort_index()
print(s_dHCP)
print(s_placenta)

df_control = df.loc[df.Class == 'dHCP', :]
new_df_control = pd.DataFrame()

seed(1)
for curr_gw_cat in s_placenta.index:
    print(curr_gw_cat)
    curr_df_control = df_control.loc[df.GW_Cat == curr_gw_cat, :]

    while curr_df_control.shape[0] > s_placenta[curr_gw_cat]:
        k = sample(sorted(curr_df_control.index), 1)
        print(curr_df_control.shape)
        curr_df_control = curr_df_control.drop(k, axis=0)

    new_df_control = pd.concat([new_df_control, curr_df_control])

df = pd.concat([df.loc[df.Class == 'Placenta', :], new_df_control], axis=0).reset_index(drop=True)

s_dHCP = df.loc[df.Class == 'dHCP', 'GW_Cat'].value_counts().sort_index()
s_placenta = df.loc[df.Class == 'Placenta', 'GW_Cat'].value_counts().sort_index()
print(s_dHCP)
print(s_placenta)

df_chd = pd.read_csv('data_base.csv')
df = pd.concat([df, df_chd], axis=0).reset_index(drop=True)
df = df[(df.GW >= 28) & (df.GW <= 34)].reset_index(drop=True)

df.drop('GW_Cat', axis=1).to_csv('data_dPC10.csv', index_label=False)
