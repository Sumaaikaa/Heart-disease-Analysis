 USE heart_data;
USE heart_data;
CREATE TABLE heart_table(
  id INT PRIMARY KEY,
    age INT,
    origin VARCHAR(100), -- Categorical: e.g., location
    sex VARCHAR(50), -- Male  / Female 
    cp VARCHAR(50), -- Chest pain type: 'typical angina', 'atypical angina', 'non-anginal', 'asymptomatic'
    trestbps INT, -- Resting blood pressure (mm Hg)
    chol INT, -- Serum cholesterol (mg/dl)
    fbs BOOLEAN, -- Fasting blood sugar >120 mg/dl (TRUE/FALSE)
    restecg VARCHAR(50), -- Resting ECG: 'normal', 'stt abnormality', 'lv hypertrophy'
    thalach INT, -- Max heart rate achieved
    exang BOOLEAN, -- Exercise-induced angina (TRUE/FALSE)
    oldpeak FLOAT, -- ST depression
    slope VARCHAR(20), -- Slope of ST: 'upsloping', 'flat', 'downsloping'
    ca TINYINT, -- Number of major vessels (0–3)
    thal VARCHAR(50), -- Thalassemia: 'normal', 'fixed defect', 'reversible defect'
    num INT -- Heart disease severity: '0' (no disease), '1', '2', '3', '4'
);
LOAD DATA INFILE 'C:/ProgramData/MySQL/MySQL Server 8.0/Uploads/heart_disease_cleaned.csv'
 INTO TABLE heart_table
 FIELDS TERMINATED BY ','
 LINES TERMINATED BY '\n'
 IGNORE 1 ROWS
(id,age,origin,sex,cp,trestbps,chol,fbs,restecg,thalach,exang, oldpeak,slope,ca,thal,num)