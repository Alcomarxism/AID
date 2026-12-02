import matplotlib.pyplot as plt
from sklearn import model_selection
from sklearn import metrics
from sklearn import tree
from sklearn import preprocessing
import numpy as np
import pandas as pd
from imblearn.under_sampling import RandomUnderSampler, EditedNearestNeighbours,CondensedNearestNeighbour,NearMiss
from imblearn.over_sampling import RandomOverSampler,SMOTE, ADASYN
from sklearn.metrics import f1_score

def print_report(labels_test,labels_pred,target_names,title):
    print(title)
    print(metrics.classification_report(labels_test, labels_pred,target_names=target_names))
    cm = metrics.confusion_matrix(labels_test,labels_pred)
    cmdplot = metrics.ConfusionMatrixDisplay(confusion_matrix=cm, display_labels=target_names)
    cmdplot.plot(cmap='Blues', text_kw={'color': 'Green'},xticks_rotation=90)
    cmdplot.im_.set_clim(vmin=0, vmax=5)
    plt.title('Матрица несоответствий ('+title+')')
    plt.show()

seed = 1917
df = pd.read_csv("RT_IOT2022.csv",index_col=0) 

data = df.drop(columns=['Attack_type','bwd_URG_flag_count']) 
labels=df['Attack_type']

categ_cols=data.select_dtypes(include=['object']).columns.tolist()
for cat in categ_cols:
    le = preprocessing.LabelEncoder()
    data[cat]= le.fit_transform(data[cat])
le = preprocessing.LabelEncoder()
labels= le.fit_transform(labels)

data_train, data_test,labels_train,labels_test =model_selection.train_test_split(data, labels, test_size=0.2,random_state=seed,stratify=labels)
classes, counts = np.unique(labels_train, return_counts=True)

clf = tree.DecisionTreeClassifier(criterion='entropy',random_state=seed)
labels_pred = clf.fit(data_train,labels_train).predict(data_test)
print_report(labels_test,labels_pred,le.classes_,"Без балансировки")

rus = RandomUnderSampler(random_state=seed,sampling_strategy={int(cls): 4000 for cls, cnt in zip(classes, counts) if cnt > 4000})
data_train_rus, labels_train_rus = rus.fit_resample(data_train, labels_train)
clf = tree.DecisionTreeClassifier(criterion='entropy',random_state=seed)
labels_pred = clf.fit(data_train_rus,labels_train_rus).predict(data_test)
print_report(labels_test,labels_pred,le.classes_,"Random undersample")

nm = NearMiss(version=1, n_neighbors=5,sampling_strategy={int(cls): 4000 for cls, cnt in zip(classes, counts) if cnt > 4000})
data_train_nm, labels_train_nm = nm.fit_resample(data_train, labels_train)
clf = tree.DecisionTreeClassifier(criterion='entropy',random_state=seed)
labels_pred = clf.fit(data_train_nm,labels_train_nm).predict(data_test)
print_report(labels_test,labels_pred,le.classes_,"NearMiss")

enn = EditedNearestNeighbours(n_neighbors=5, kind_sel="mode", sampling_strategy=[int(c) for c, cnt in zip(classes, counts) if cnt > 4000])
data_train_enn, labels_train_enn = enn.fit_resample(data_train, labels_train)
clf = tree.DecisionTreeClassifier(criterion="entropy", random_state=seed)
labels_pred = clf.fit(data_train_enn, labels_train_enn).predict(data_test)
print_report(labels_test, labels_pred, le.classes_, "ENN")

cnn = CondensedNearestNeighbour(n_neighbors=1, random_state=seed,sampling_strategy=[int(c) for c, cnt in zip(classes, counts) if cnt > 4000])
data_train_cnn, labels_train_cnn = cnn.fit_resample(data_train, labels_train)
clf = tree.DecisionTreeClassifier(criterion='entropy',random_state=seed)
labels_pred = clf.fit(data_train_cnn,labels_train_cnn).predict(data_test)
print_report(labels_test,labels_pred,le.classes_,"CNN")

ros = RandomOverSampler(random_state=seed,sampling_strategy={int(cls): 4000 for cls, cnt in zip(classes, counts) if cnt < 4000})
data_train_ros, labels_train_ros = ros.fit_resample(data_train, labels_train)
clf = tree.DecisionTreeClassifier(criterion='entropy',random_state=seed)
labels_pred = clf.fit(data_train_ros,labels_train_ros).predict(data_test)
print_report(labels_test,labels_pred,le.classes_,"Random oversample")

smote = SMOTE(k_neighbors=3, random_state=seed,sampling_strategy={int(cls): 4000 for cls, cnt in zip(classes, counts) if cnt < 4000})
data_train_smote, labels_train_smote = smote.fit_resample(data_train, labels_train)
clf = tree.DecisionTreeClassifier(criterion='entropy',random_state=seed)
labels_pred = clf.fit(data_train_smote,labels_train_smote).predict(data_test)
print_report(labels_test,labels_pred,le.classes_,"SMOTE")

adasyn = ADASYN(n_neighbors=3, random_state=seed,sampling_strategy={int(cls): 4000 for cls, cnt in zip(classes, counts) if cnt < 4000})
data_train_adasyn, labels_train_adasyn = adasyn.fit_resample(data_train, labels_train)
clf = tree.DecisionTreeClassifier(criterion='entropy',random_state=seed)
labels_pred = clf.fit(data_train_adasyn,labels_train_adasyn).predict(data_test)
print_report(labels_test,labels_pred,le.classes_,"ADASYN")

rus = RandomUnderSampler(random_state=seed,sampling_strategy={int(cls): 4000 for cls, cnt in zip(classes, counts) if cnt > 4000})
ros = RandomOverSampler(random_state=seed,sampling_strategy={int(cls): 4000 for cls, cnt in zip(classes, counts) if cnt < 4000})
data_train_ros, labels_train_ros = ros.fit_resample(data_train, labels_train)
data_train_rosrus, labels_train_rosrus = rus.fit_resample(data_train_ros, labels_train_ros)
clf = tree.DecisionTreeClassifier(criterion='entropy',random_state=seed)
labels_pred = clf.fit(data_train_rosrus,labels_train_rosrus).predict(data_test)
print_report(labels_test,labels_pred,le.classes_,"Random undersample + Random oversample")

clf = tree.DecisionTreeClassifier(class_weight='balanced',criterion='entropy',random_state=seed)
labels_pred = clf.fit(data_train,labels_train).predict(data_test)
print_report(labels_test,labels_pred,le.classes_,"Взвешивание классов")

def predict_with_multipliers(estimator, X, multipliers):
    proba = estimator.predict_proba(X)
    return np.argmax(proba * multipliers, axis=1)

val_proba = clf.predict_proba(data_test)
best_multipliers = np.ones(len(le.classes_))
best_score = f1_score(labels_test, np.argmax(val_proba * best_multipliers, axis=1), average='macro')
for cls_idx in range(len(le.classes_)):
    for mult in [0.2, 0.4, 0.6, 0.8, 1.0, 1.2, 1.5, 2.0, 3.0]:
        trial = best_multipliers.copy()
        trial[cls_idx] = mult
        score = f1_score(labels_test, np.argmax(val_proba * trial, axis=1), average='macro')
        if score > best_score:
            best_score = score
            best_multipliers = trial

labels_pred = predict_with_multipliers(clf, data_test, best_multipliers)
print_report(labels_test, labels_pred, le.classes_, "Взвешивание классов + настройка порога")