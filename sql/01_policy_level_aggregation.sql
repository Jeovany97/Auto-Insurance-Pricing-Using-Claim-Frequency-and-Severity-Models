-- Policy-level dataset in SQL (same logic as R/01_data_prep.R).
-- Tables expected: freq(IDpol, ClaimNb, Exposure, ...)  and  sev(IDpol, ClaimAmount)
-- KEY POINT: aggregate the claim table to ONE ROW PER POLICY *before* joining,
-- otherwise every claim row would repeat the policy's exposure.

WITH pol_sev AS (
    SELECT IDpol,
           COUNT(*)                                    AS n_claims_sev,
           SUM(ClaimAmount)                            AS loss_total,
           SUM(MIN(ClaimAmount, 100000))               AS loss_capped,      -- GREATEST/LEAST in other dialects
           SUM(MAX(ClaimAmount - 100000, 0))           AS loss_excess,
           MAX(ClaimAmount)                            AS max_claim
    FROM sev
    GROUP BY IDpol
)
SELECT f.IDpol,
       f.ClaimNb,
       MIN(f.ClaimNb, 4)                               AS ClaimNb_cap,
       MIN(f.Exposure, 1.0)                            AS Exposure,
       f.Exposure                                      AS Exposure_raw,
       COALESCE(s.n_claims_sev, 0)                     AS n_claims_sev,
       COALESCE(s.loss_total, 0)                       AS loss_total,
       COALESCE(s.loss_capped, 0)                      AS loss_capped,
       COALESCE(s.loss_excess, 0)                      AS loss_excess
FROM freq f
LEFT JOIN pol_sev s ON s.IDpol = f.IDpol;

-- Portfolio metrics (run over the result above, saved as policy_level)
-- SELECT SUM(ClaimNb)*1.0/SUM(Exposure)                    AS frequency,
--        SUM(loss_total)*1.0/SUM(n_claims_sev)             AS severity,
--        SUM(loss_total)*1.0/SUM(Exposure)                 AS pure_premium
-- FROM policy_level;
