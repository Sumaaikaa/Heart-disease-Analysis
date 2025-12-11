
USE hospital_data;
CREATE TABLE hos_table(
Date DATE,
    Medication_Revenue DECIMAL(10, 2),
    Consultation_Revenue DECIMAL(10, 2),
    Doctor_Type VARCHAR(50),
    Financial_Class VARCHAR(50),
    Patient_Type VARCHAR(50),
    Entry_Time TIME,
    Post_Consultation_Time TIME,
    Completion_Time TIME,
    Patient_ID VARCHAR(20) 
);

LOAD DATA INFILE 'C:/ProgramData/MySQL/MySQL Server 8.0/Uploads/hospital_data_sampleee.csv'
 INTO TABLE hos_table
 FIELDS TERMINATED BY ','
 LINES TERMINATED BY '\n'
 IGNORE 1 ROWS
 (Date, Medication_Revenue,Consultation_Revenue,Doctor_Type,Financial_Class,Patient_Type,Entry_Time,Post_Consultation_Time,Completion_Time,Patient_ID)