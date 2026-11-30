-- Database migration to store the confidence bounds of the observed incidence
-- in calibration summaries (Kaplan-Meier bounds for survival models)

{DEFAULT @table_prefix = ''}

IF COL_LENGTH('@database_schema.@table_prefixcalibration_summary', 'observed_incidence_lb') IS NULL
BEGIN
  ALTER TABLE @database_schema.@table_prefixcalibration_summary
  ADD observed_incidence_lb float;
END;

IF COL_LENGTH('@database_schema.@table_prefixcalibration_summary', 'observed_incidence_ub') IS NULL
BEGIN
  ALTER TABLE @database_schema.@table_prefixcalibration_summary
  ADD observed_incidence_ub float;
END;
