CREATE DATABASE IF NOT EXISTS online_retail_analytics;
USE online_retail_analytics;
SHOW TABLES;
CREATE TABLE IF NOT EXISTS raw_online_retail (
    InvoiceNo   VARCHAR(30),
    StockCode   VARCHAR(50),
    Description TEXT,
    Quantity    VARCHAR(30),
    InvoiceDate VARCHAR(40),
    UnitPrice   VARCHAR(40),
    CustomerID  VARCHAR(30),
    Country     VARCHAR(100)
);
-- It Is used to remove all recods(raws) of the table and remain only structure of the table columns
-- TRUNCATE TABLE raw_online_retail;

-- Best way to load large csv data 
LOAD DATA LOCAL INFILE
'C:/Users/vasav/OneDrive/Desktop/DA_PROJECTS/Project_2/online_retail_utf8.csv'
INTO TABLE raw_online_retail
CHARACTER SET UTF8MB4
FIELDS TERMINATED BY ','
OPTIONALLY ENCLOSED BY '"'
LINES TERMINATED BY '\r\n'
IGNORE 1 LINES
(InvoiceNo, StockCode, Description, Quantity,
 InvoiceDate, UnitPrice, CustomerID, Country);
 -- Below given queries used to set permission of the table and database for the both side (client + server)
--  SHOW GLOBAL VARIABLES LIKE 'local_infile';
--  SET GLOBAL local_infile = 1;
-- Step 2: Enable local loading on the Workbench Client
-- This is the second important setting.
-- 1. Go to the MySQL Workbench home screen.
-- 2. Find your MySQL connection.
-- 3. Right-click the connection and select Edit Connection.
-- 4. Open the Advanced tab.
-- 5. Find the Others text box.
-- 6. Add this exact line: OPT_LOCAL_INFILE=1
-- 7. Click OK to save.
-- 8. Disconnect and reconnect to MySQL Workbench.
 --   Verify datatype and other info of columns
DESCRIBE raw_online_retail;
SELECT * 
 FROM 
 raw_online_retail;
 
 SELECT COUNT(*) AS total_rows
 FROM 
 raw_online_retail;
 
SELECT CustomerID
 FROM 
 raw_online_retail
 ORDER BY CustomerID DESC;

