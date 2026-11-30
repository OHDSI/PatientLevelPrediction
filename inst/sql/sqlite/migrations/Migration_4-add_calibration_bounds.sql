-- Database migration to store the confidence bounds of the observed incidence
-- in calibration summaries (Kaplan-Meier bounds for survival models)

{DEFAULT @table_prefix = ''}

ALTER TABLE @database_schema.@table_prefixcalibration_summary
ADD COLUMN observed_incidence_lb float;

ALTER TABLE @database_schema.@table_prefixcalibration_summary
ADD COLUMN observed_incidence_ub float;
