# Memory-mode output tables (fvsSetMemoryTables and the fvsTable* API in
# dbsqlite/dbstables.f90), read through the FVS shared library (bin/FVS.so, or
# bin/FVS.dll on Windows) with the IE default selected.
# Each test prints PASS or FAIL and exits non-zero on failure.

all : ctypes R

ctypes :
	@echo Test memtables_ctypes: memory tables match the SQLite file output
	-python3 memtables_ctypes.py
	@echo Test memtables_ctypes ended

R :
	@echo Test memtables_r: read memory tables from R with .Fortran
	-Rscript memtables_r.R
	@echo Test memtables_r ended
