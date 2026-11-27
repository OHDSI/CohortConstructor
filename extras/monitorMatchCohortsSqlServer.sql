/* Optional: run in a SECOND SSMS connection while the R benchmark is busy.
   Replace 123 with the session_id printed by benchmarkMatchCohortsSqlServer().
   These SELECTs do not change database configuration or clear any caches.
   Viewing another connection can require VIEW SERVER STATE (SQL Server 2019
   and earlier) or VIEW SERVER PERFORMANCE STATE (SQL Server 2022 and later).
   Reference: https://learn.microsoft.com/en-us/sql/relational-databases/system-dynamic-management-views/sys-dm-exec-requests-transact-sql
*/
DECLARE @session_id int = 123;

SELECT
    SYSDATETIMEOFFSET() AS captured_at,
    r.session_id,
    r.status,
    r.command,
    r.total_elapsed_time AS elapsed_ms,
    r.cpu_time AS cpu_ms,
    r.reads,
    r.logical_reads,
    r.writes,
    r.wait_type,
    r.wait_time AS wait_ms,
    r.wait_resource,
    r.blocking_session_id,
    r.granted_query_memory AS granted_memory_pages,
    SUBSTRING(t.text, (r.statement_start_offset / 2) + 1,
        ((CASE r.statement_end_offset WHEN -1 THEN DATALENGTH(t.text)
            ELSE r.statement_end_offset END - r.statement_start_offset) / 2) + 1
    ) AS current_statement
FROM sys.dm_exec_requests AS r
OUTER APPLY sys.dm_exec_sql_text(r.sql_handle) AS t
WHERE r.session_id = @session_id;

SELECT
    SYSDATETIMEOFFSET() AS captured_at,
    session_id,
    request_time,
    grant_time,
    requested_memory_kb,
    required_memory_kb,
    granted_memory_kb,
    used_memory_kb,
    max_used_memory_kb,
    wait_time_ms
FROM sys.dm_exec_query_memory_grants
WHERE session_id = @session_id;

-- This is the cached compiled plan, rather than an actual execution plan.
-- Save the XML if available, together with the two result grids above.
SELECT p.query_plan
FROM sys.dm_exec_requests AS r
OUTER APPLY sys.dm_exec_query_plan(r.plan_handle) AS p
WHERE r.session_id = @session_id;
