from sklearn.inspection import DecisionBoundaryDisplay
from sklearn.metrics import accuracy_score, classification_report, f1_score

# Classification Models
from sklearn.svm import LinearSVC
from sklearn.linear_model import LogisticRegression
from sklearn.ensemble import RandomForestClassifier
from sklearn.tree import DecisionTreeClassifier
from sklearn.neighbors import KNeighborsClassifier
import pandas as pd
import numpy as np

df = pd.read_csv('data_dPC10_GW_comb_boost_norm.csv').drop(['Subject', 'GW'], axis=1)
df = df.drop(df[df.Class == 'Placenta'].index, axis=0).reset_index(drop=True)

y = df['Class']

map_dict = {'Control': 0, 'Case': 1, 'dHCP': 0}
y = [map_dict[x] for x in y]

x = df.drop('Class', axis=1)
non_required = ['-M-', '-D-', 'Quad', 'Cube', 'Inve', 'Loga', 'Inte', 'Diff', 'Inta']
base_features = [feature for feature in x.columns if sum([sequence in feature for sequence in non_required]) == 0]
x = x.loc[:, base_features]

s_ConCas = pd.read_csv('intraclass_ConCas.csv', index_col=0)
s_CasHCP = pd.read_csv('intraclass_CasHCP.csv', index_col=0)
s_ConHCP = pd.read_csv('intraclass_ConHCP.csv', index_col=0)

s_ConCas = s_ConCas.loc[base_features, :]
s_CasHCP = s_CasHCP.loc[base_features, :]
s_ConHCP = s_ConHCP.loc[base_features, :]

lamb1 = 0.01
lamb2 = 0.01
lamb3 = 0.98

s = pd.Series([1/(s_ConCas.loc[feature, :].values[0])*lamb1 + 1/(s_CasHCP.loc[feature, :].values[0])*lamb2 + s_ConHCP.loc[feature, :].values[0]*lamb3 for feature in x.columns], index=x.columns).sort_values(ascending=True)

# df = df.loc[:, list(s.index[:2]) + ['Class']]
df = df.loc[:, ['Depth_Avg', 'VolCP_R'] + ['Class']]
print(df)


def create_model(model_name, train_x, train_y):
    # Classification models
    if model_name == 'SVC':
        return LinearSVC(C=0.5, random_state=20, class_weight={0: np.mean(y), 1: 1 - np.mean(y)}).fit(train_x, train_y)
    elif model_name == 'LOG':
        return LogisticRegression(max_iter=500, random_state=20).fit(train_x, train_y)
    elif model_name == 'RF':
        return RandomForestClassifier(random_state=20).fit(train_x, train_y)
    elif model_name == 'KNN':
        return KNeighborsClassifier(3).fit(train_x, train_y)
    elif model_name == 'CART':
        return DecisionTreeClassifier(random_state=20).fit(train_x, train_y)


def svm_plot(X, y, type='2D'):
    from sklearn.svm import SVC
    import numpy as np
    import matplotlib.pyplot as plt
    # from sklearn import svm

    def make_meshgrid(x, y, h=.02):
        x_min, x_max = x.min() - 1, x.max() + 1
        y_min, y_max = y.min() - 1, y.max() + 1
        xx, yy = np.meshgrid(np.arange(x_min, x_max, h), np.arange(y_min, y_max, h))
        return xx, yy

    def plot_contours(ax, clf, xx, yy, **params):
        Z = clf.predict(np.c_[xx.ravel(), yy.ravel()])
        Z = Z.reshape(xx.shape)
        out = ax.contourf(xx, yy, Z, **params)
        return out

    clf = create_model('SVC', X, y)
    print(accuracy_score(y, clf.predict(X)))
    print(f1_score(y, clf.predict(X)))

    if type == '2D':
        fig, ax = plt.subplots()
        # title for the plots
        title = ('Decision surface of linear SVC ')
        # Set-up grid for plotting.
        # print(X)
        # print(X.iloc[:, :1].columns)
        X0, X1 = X.iloc[:, 0], X.iloc[:, 1]
        xx, yy = make_meshgrid(X0, X1)
        print(clf.coef_)
        print(clf.intercept_)
        # y = y.map({0: 'No Fatigue', 1: 'Substancial Fatigue'})

        plot_contours(ax, clf, xx, yy, cmap=plt.cm.coolwarm, alpha=0.6)
        l_fas = ['Control', 'CHD']
        col_fas = ['tab:blue', 'tab:red']

        y = pd.Series(y)

        for fas in y.unique():
            idx = y[y == fas].index
            ax.scatter(X.iloc[idx, 0], X.iloc[idx, 1], c=col_fas[int(fas)], cmap=plt.cm.coolwarm, s=30, edgecolors='k', label=l_fas[int(fas)])
        ax.set_xlabel('$Depth_{Avg}$')
        ax.set_ylabel('$VolCP_{R}$')
        # ax.set_xlabel('$\delta_{A1}$/$\delta_{A2}$')
        # ax.set_xticks(())
        # ax.set_yticks(())
        ax.legend(loc='upper center')
        ax.set_xlim([0.4, 1])
        ax.set_ylim([0.35, 0.9])
        # plt.show()

        plt.savefig('svmVIS2.pdf', bbox_inches='tight')


    elif type == '2D2':
        # clf = LinearSVC(C=C, loss="hinge", random_state=42, dual="auto").fit(X, y)
        # obtain the support vectors through the decision function
        decision_function = clf.decision_function(X)
        # we can also calculate the decision function manually
        # decision_function = np.dot(X, clf.coef_[0]) + clf.intercept_[0]
        # The support vectors are the samples that lie within the margin
        # boundaries, whose size is conventionally constrained to 1
        support_vector_indices = np.where(np.abs(decision_function) <= 1 + 1e-15)[0]
        support_vectors = X[support_vector_indices]

        plt.subplot(1, 2, i + 1)
        plt.scatter(X[:, 0], X[:, 1], c=y, s=30, cmap=plt.cm.Paired)
        ax = plt.gca()
        DecisionBoundaryDisplay.from_estimator(clf, X, ax=ax, grid_resolution=50, plot_method="contour", colors="k",
                                               levels=[-1, 0, 1], alpha=0.5, linestyles=["--", "-", "--"])
        plt.scatter(support_vectors[:, 0], support_vectors[:, 1], s=100, linewidth=1, facecolors="none", edgecolors="k")

    elif type == '3D':
        # make it binary classification problem
        X = np.array(X)
        y = np.array(y)

        X = X[np.logical_or(y == 0, y == 1)]
        Y = y[np.logical_or(y == 0, y == 1)]

        # print(X)
        # print(y)

        # The equation of the separating plane is given by all x so that np.dot(svc.coef_[0], x) + b = 0.
        # Solve for w3 (z)
        z = lambda x, y: (-clf.intercept_[0] - clf.coef_[0][0] * x - clf.coef_[0][1] * y) / clf.coef_[0][2]

        tmp = np.linspace(0, 2, 30)
        x, y = np.meshgrid(tmp, tmp)

        fig = plt.figure()
        ax = fig.add_subplot(111, projection='3d')
        ax.plot3D(X[Y == 0, 0], X[Y == 0, 1], X[Y == 0, 2], 'ob')
        ax.plot3D(X[Y == 1, 0], X[Y == 1, 1], X[Y == 1, 2], 'sr')
        ax.plot_surface(x, y, z(x, y))
        ax.view_init(30, 60)
        plt.show()


svm_plot(df.reset_index(drop=True).drop('Class', axis=1), y, '2D')
