--PROJECT: Travel Insurance Risk Analysis and Premium Pricing
--Author: Salim Ouled-Mohamed

--PART 1: DATA QUALITY ASSESSMENT

--1.1 Dataset overview

Select  
  COUNT(*) AS total_policies,
  COUNT(DISTINCT Destination) AS total_destinations,
  COUNT(DISTINCT Agency) AS total_agencies,
  COUNT(DISTINCT "Product Name") AS total_products
FROM policies;

--1.2 Checking for missing and suspicious values

SELECT
     SUM(CASE WHEN AGE > 100 THEN 1 ELSE 0 END) AS suspicious_age,
	 SUM(CASE WHEN DURATION < 0 THEN 1 ELSE 0 END) AS negative_duration,
	 SUM(CASE WHEN Duration = 0 THEN 1 ELSE 0 END) AS zero_duration,
     SUM(CASE WHEN "Net Sales" < 0 THEN 1 ELSE 0 END) AS negative_sales,
     SUM(CASE WHEN Gender IS NULL OR Gender = '' THEN 1 ELSE 0 END) AS missing_gender
FROM policies;

--1.3 Investigating suspicious ages

SELECT 
    Age,
    COUNT(*) AS frequency
FROM policies
WHERE Age > 100
GROUP BY Age	 
ORDER BY frequency DESC;
-- All 984 iinvestigations above age 100 have age 118 which suggests a potential placeholder or recording error. We replace age 118 with NULL to preserve other policy information.

-- 1.4 Investigating invalid travel durations

SELECT
    Duration,
    COUNT(*) AS frequency,
    MIN("Net Sales") AS minimum_sales,
    MAX("Net Sales") AS maximum_sales
FROM policies
WHERE Duration <= 0
GROUP BY Duration
ORDER BY Duration ASC;
-- Negative durations are logically invalid and will be excluded. Zero durations are ambiguous as we cannot determine whether they represent same day trips or recording errors.
--Therefore, they will be replaced with null. Other information from these policies will be preserved.

-- 1.5 Investigating negative sales

SELECT
    Claim,
    COUNT(*) AS frequency,
    MIN("Net Sales") AS minimum_sales,
    MAX("Net Sales") AS maximum_sales,
    AVG("Net Sales") AS average_sales
FROM policies
WHERE "Net Sales" < 0
GROUP BY Claim;
-- Negative sales may represent refunds, cancellations or accounting adjustments. 3 negative sales records contain reported claims. We exclude negative sales from the primary pricing
-- analysis and assess their impact through sensitivity analysis.

--1.6 investigating missing gender

SELECT
    Gender,
    COUNT(*) AS frequency,
    ROUND(100.0 * COUNT(*) / 
        (SELECT COUNT(*) FROM policies), 2) AS percentage
FROM policies
GROUP BY Gender;
-- Gender information is missing for 71.23% of records. We excluse gender from risk modelling due to insufficient coverage. All otherwise eligible observations are preserved

-- PART 2: DATA CLEANING

-- 2.1 Creating a cleaned dataset

CREATE VIEW policies_clean AS

SELECT
    Agency,
    "Agency Type" AS agency_type,
    "Distribution Channel" AS distribution_channel,
    "Product Name" AS product_name,
    Claim,
    CASE WHEN Duration = 0 THEN NULL
         ELSE Duration END AS duration,
    Destination,
    "Net Sales" AS net_sales,
    "Commision (in value)" AS commission,
    CASE WHEN Age = 118 THEN NULL
         ELSE Age END AS age
FROM policies
WHERE Duration >= 0
AND "Net Sales" >= 0;

-- 2.2 Verifying the cleaned dataset
SELECT
    COUNT(*) AS total_policies,
    MIN(Duration) AS minimum_duration,
    MAX(Age) AS maximum_age,
    MIN(net_sales) AS minimum_sales
FROM policies_clean;
-- The cleaned dataset contains 62643 observations, retaining 98.92% of the original dataset. 

-- Part 3: Actuarial risk analysis

-- 3.1 overall claim probability
SELECT
    COUNT(*) AS total_policies,
    SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END) AS total_claims,
    ROUND(100.0 * SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END)
    / COUNT(*), 4) AS claim_probability
FROM policies_clean;
-- The overall observed claim probability is 1.475%. Approximately 15 claims were reported per 1000 policies.

-- 3.2 Claim probability by destination

SELECT
    Destination,
    COUNT(*) AS total_policies,
    SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END)
        AS total_claims,
    ROUND(100.0 * SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END)
        / COUNT(*), 4) AS claim_probability
FROM policies_clean
GROUP BY Destination
HAVING COUNT(*) >= 500
ORDER BY claim_probability DESC; 
-- Singapore recorded the highest observed claim probability among destinations with at least 500 policies (4.265%). This represents approximately 2.89 times the overall rate.
-- Singapore accounts for approximately 60.82% of all policies with claims despite representing 21.04% of policies.

-- 3.3 Claim probability by age group 

SELECT
    CASE
        WHEN age < 25 THEN 'Under 25'
        WHEN age < 35 THEN '25-34'
        WHEN age < 45 THEN '35-44'
        WHEN age < 60 THEN '45-59'
        ELSE '60+'
    END AS age_group,

    COUNT(*) AS total_policies,

    SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END)
        AS total_claims,

    ROUND(100.0 * SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END)
        / COUNT(*), 4) AS claim_probability

FROM policies_clean

WHERE age IS NOT NULL

GROUP BY age_group

ORDER BY MIN(age);
-- Claim probability a U-shaped pattern across age groups. Travellers under 25 recorded the highest claim rate (2.696%), while those aged 35-44 recorded the lowest (0.9821%).
-- Claim probability increases with age. 

-- 3.4 Claim probability by travel duration

SELECT
    CASE
        WHEN duration <= 7 THEN '1-7 days'
        WHEN duration <= 14 THEN '8-14 days'
        WHEN duration <= 30 THEN '15-30 days'
        WHEN duration <= 60 THEN '31-60 days'
        WHEN duration <= 90 THEN '61-90 days'
        ELSE '91+ days'
    END AS duration_group,

    COUNT(*) AS total_policies,

    SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END)
        AS total_claims,

    ROUND(100.0 * SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END)
        / COUNT(*), 4) AS claim_probability

FROM policies_clean

WHERE duration IS NOT NULL

GROUP BY duration_group

ORDER BY MIN(duration);
-- Observed claim probability increases across all duration groups. Policies exceeding 90 days exhibit approximately 5.34 times the claim probability of policies lasting 1-7 days.
-- Travel duration appears to be a relevant pricing variable.

--PART 4: INSURANCE PRODUCT ANALYSIS

-- 4.1 Claim probability and average sales by product

SELECT
    product_name,
    COUNT(*) AS total_policies,

    SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END)
        AS total_claims,

    ROUND(100.0 * SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END)
        / COUNT(*), 4) AS claim_probability,

    ROUND(AVG(net_sales), 2) AS average_sales,

    ROUND(AVG(duration), 2) AS average_duration

FROM policies_clean

GROUP BY product_name
HAVING COUNT(*) >= 500

ORDER BY claim_probability DESC;
-- The Annual Silver Plan exhibits the highest observed claim probability (11.1664%) and anverage net sales (224.55). Its extended coverage might be the reason of the higher claim risk.
-- The Cancellation Plan exhibits the lowest observed claim rate (0.2322%) despite having the largest policy volume. Claim severity data would be required to assess profitability.

-- Part 5: Sensitivity Analysis 

-- 5.1 Impact of excluding negative sales
SELECT
    'Including negative sales' AS scenario,
    COUNT(*) AS total_policies,
    SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END)
        AS total_claims,
    ROUND(100.0 * SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END)
        / COUNT(*), 4) AS claim_probability
FROM policies
WHERE Duration >= 0

UNION ALL

SELECT
    'Excluding negative sales' AS scenario,
    COUNT(*) AS total_policies,
    SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END)
        AS total_claims,
    ROUND(100.0 * SUM(CASE WHEN Claim = 'Yes' THEN 1 ELSE 0 END)
        / COUNT(*), 4) AS claim_probability
FROM policies_clean;
-- This final step proves that excluding negative sales increased the observed claim probability from 1.464% to 1.475%. The absolute difference of 0.011 percentage points
-- suggests that the overall claim probability is relatively robust to this data-cleaning decision.
