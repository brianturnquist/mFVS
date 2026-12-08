
all : iet01 iet02 iet03 compress iedb calibStats DBReportTest econdb \
	firedb climdb climate climatePutGet maxActs ccadj nested IELimit IEDiag IEStubOnly \
	IECoreOptions IEFireTables IEFix03 IEFix04 IEFix05 IEFix07 IEFix08 IEFix08a IEFix10 IEFix11

iet01 :
	@echo Test iet01, basic functionality
	rm -f iet01_out.db
	-../../bin/FVS --variant=ie --keywordfile=iet01.key
	-grep -v "\-999" iet01.sum      > iet01.tmp
	-grep -v "\-999" iet01.sum.save > iet01.tmp.save
	-diff -w iet01.tmp iet01.tmp.save
	rm -f iet01.tmp iet01.tmp.save
	-sqlite3 iet01_out.db < iet01_out_sqlite.sql > iet01_db_dump.txt
	-diff -w iet01_db_dump.txt iet01_db_dump.txt.save
	@echo Test iet01 ended

iet02 :
	@echo Test iet02, test use of stop/restart, same as iet01.
	rm -f iet01_out.db
	-../../bin/FVS --variant=ie --keywordfile=iet01.key --stoppoint=2,2040,iet02.stop
	-../../bin/FVS --variant=ie --restart=iet02.stop
	grep -v "\-999" iet01.sum      > iet01.tmp
	grep -v "\-999" iet01.sum.save > iet01.tmp.save
	-diff -w iet01.tmp iet01.tmp.save
	rm -f iet01.tmp iet01.tmp.save
	-sqlite3 iet01_out.db < iet01_out_sqlite.sql > iet02_db_dump.txt
	-diff -w iet02_db_dump.txt iet02_db_dump.txt.save
	@echo Test iet02 ended

iet03 :
	@echo Test iet03, simple test of ffe with stop/restart
	-../../bin/FVS --variant=ie --keywordfile=iet03.key --stoppoint=1,2003,iet03.stop
	-../../bin/FVS --variant=ie --restart=iet03.stop
	grep -v "\-999" iet03.sum      > iet03.tmp
	grep -v "\-999" iet03.sum.save > iet03.tmp.save
	-diff -w iet03.tmp iet03.tmp.save
	rm -f iet03.tmp iet03.tmp.save
	@echo Test iet03 ended

iedb :
	@echo Test ie database read and write
	rm -f FVSieOut.db
	-../../bin/FVS --variant=ie --keywordfile=ie.key
	-sqlite3 FVSieOut.db < FVSieOut.sql > ie_db_dump.txt
	-diff -w ie_db_dump.txt ie_db_dump.txt.save
	@echo Test ie database ended

compress :
	@echo Test ie compress
	-../../bin/FVS --variant=ie --keywordfile=compress.key
	-diff -w compress.out compress.out.save
	@echo Test ie compress ended

calibStats :
	@echo Test FVS_CalibStats read and write
	rm -f calibStats.db
	-../../bin/FVS --variant=ie --keywordfile=calibStats.key
	-sqlite3 calibStats.db ".header on" "select StandID,TreeSize,SpeciesFVSnum,\
        SpeciesFVS,NumTrees,round(ScaleFactor,3),round(StdErrRatio,2) \
        from FVS_CalibStats" > calibStats_dump.txt
	-diff -w calibStats_dump.txt calibStats_dump.txt.save
	@echo Test FVS_CalibStats ended

DBReportTest :
	@echo Test Database Extension output read and write
	rm -f DBReportTest.db
	-../../bin/FVS --variant=ie --keywordfile=DBReportTest.key
	@echo Testing database returns... 
	-sqlite3 DBReportTest.db < DBReportTest.sql > DBReportTest_dump.txt
	-diff -w DBReportTest_dump.txt DBReportTest_dump.txt.save
	@echo Test FVS_DBReportTest ended

econdb :
	@echo Test econ database read and write
	rm -f EconDB_Out.db
	-../../bin/FVS --variant=ie --keywordfile=EconDB.key
	-sqlite3 EconDB_Out.db "select Year,SpeciesPLANTS,Total_Value \
   from FVS_EconHarvestValue;" > EconDB_Out.dump
	-sqlite3 EconDB_Out.db "select round(PNV,1),Mrch_BoardFoot_Volume \
   from FVS_EconSummary;" >> EconDB_Out.dump
	-diff -w EconDB_Out.dump EconDB_Out.dump.save
	@echo Test econ database ended

firedb :
	@echo Test fire database read and write
	rm -f FVSieFireOutput.db
	-../../bin/FVS --variant=ie --keywordfile=fireTest.key
	-sqlite3 FVSieFireOutput.db < Fire_db_Out.sql > fireTest_db_dump.txt
	-diff -w fireTest_db_dump.txt fireTest_db_dump.txt.save
	@echo Test fire database ended

climdb :
	@echo Test climate database read and write
	rm -f ClimOut.db
	-../../bin/FVS --variant=ie --keywordfile=Clim.key
	-sqlite3 ClimOut.db "Select SpeciesFVS,Count(SpeciesFVS) \
   from FVS_Climate group by SpeciesFVS;" > Clim.db.txt
	-diff -w Clim.db.txt Clim.db.txt.save
	@echo Test climate database ended

climate :
	@echo Test Climate-FVS
	-../../bin/FVS --variant=ie --keywordfile=climate.key
	-grep -v "\-999" climate.sum      > climate.tmp
	-grep -v "\-999" climate.sum.save > climate.tmp.save
	-diff -w climate.tmp climate.tmp.save
	rm -f climate.tmp climate.tmp.save
	@echo Test Climate-FVS ended

climatePutGet :
	@echo Test Climate-FVS with PutGet
	-../../bin/FVS --variant=ie --keywordfile=climate.key --stoppoint=1,2040,climate.stop
	-../../bin/FVS --variant=ie --restart=climate.stop
	-grep -v "\-999" climate.sum      > climate.tmp
	-grep -v "\-999" climate.sum.save > climate.tmp.save
	-diff -w climate.tmp climate.tmp.save
	rm -f climate.tmp climate.tmp.save
	@echo Test Climate-FVS with PutGet ended

maxActs :
	@echo Test having many compute statements
	-../../bin/FVS --variant=ie --keywordfile=maxActs.key
	@echo This grep command should not find the string
	-grep "OPTION/ACTIVITY STORAGE AREA IS FULL" maxActs.out
	rm -f maxActs.out
	@echo Test having many compute statements ended

ccadj :
	@echo Test THINcc with a CCADJ keyword
	-../../bin/FVS --variant=ie --keywordfile=ccadj.key
	-grep -v "\-999" ccadj.sum      > ccadj.tmp
	-grep -v "\-999" ccadj.sum.save > ccadj.tmp.save
	-diff -w ccadj.tmp ccadj.tmp.save
	rm -f ccadj.tmp ccadj.tmp.save
	@echo Test THINcc with a CCADJ keyword ended

nested :
	@echo Test Nested Addfile keyword
	-../../bin/FVS --variant=ie --keywordfile=NestedAddFile.key
	-grep -v "\-999" NestedAddFile.sum      > NestedAddFile.tmp
	-grep -v "\-999" NestedAddFile.sum.save > NestedAddFile.tmp.save
	-diff -w NestedAddFile.tmp NestedAddFile.tmp.save
	rm -f NestedAddFile.tmp NestedAddFile.tmp.save
	@echo Test Nested Addfile keyword ended
	@echo Tests\FVSie\makefile finished

IELimit :
	@echo "Test IELimit (2945 and 1235 tree records; IELIM1 stopped in 2034 and restarted)"
	rm -f IELimit.db IELimitOut.db IELimit.out IELimit.sum IELimitRestart.db IELimitRestart.out IELimitRestart.sum IELimitRestart.stop
	sqlite3 IELimit.db "ATTACH 'FVS_Data.db' AS s; CREATE TABLE FVS_StandInit AS SELECT * FROM s.FVS_StandInit WHERE Stand_ID = '01160805050028' UNION ALL SELECT * FROM s.FVS_StandInit WHERE Stand_ID = '01160805050028'; UPDATE FVS_StandInit SET Stand_ID = 'IELIM' || rowid, Stand_CN = 'IELIM' || rowid; CREATE TABLE FVS_TreeInit AS SELECT t.* FROM s.FVS_TreeInit t, (WITH RECURSIVE r(k) AS (SELECT 1 UNION ALL SELECT k+1 FROM r WHERE k<31) SELECT k FROM r) WHERE t.Stand_ID = '01160805050028' ORDER BY k, t.Tree_ID; UPDATE FVS_TreeInit SET Stand_ID = 'IELIM1', Stand_CN = 'IELIM1', Tree_ID = rowid, Tree_Count = Tree_Count/31.0; INSERT INTO FVS_TreeInit SELECT t.* FROM s.FVS_TreeInit t, (WITH RECURSIVE r(k) AS (SELECT 1 UNION ALL SELECT k+1 FROM r WHERE k<13) SELECT k FROM r) WHERE t.Stand_ID = '01160805050028' ORDER BY k, t.Tree_ID; UPDATE FVS_TreeInit SET Stand_ID = 'IELIM2', Stand_CN = 'IELIM2', Tree_ID = rowid - 2945, Tree_Count = Tree_Count/13.0 WHERE Stand_ID = '01160805050028';"
	-../../bin/FVS --variant=ie --keywordfile=IELimit.key
	-../../bin/FVS --variant=ie --keywordfile=IELimitRestart.key --stoppoint=2,2034,IELimitRestart.stop
	-../../bin/FVS --variant=ie --restart=IELimitRestart.stop
	@echo "Test IELimit ended"

IEDiag :
	@echo Test IEDiag, keyword, expression and database diagnostics
	rm -f IEDiag.db IEDiag.out IEDiag.trl IEDiag_RegenRpt.txt fort.15 fort.16
	-../../bin/FVS --variant=ie --keywordfile=IEDiag.key
	@echo Test IEDiag ended

IEStubOnly :
	@echo "Test IEStubOnly (MOD14 stub-only extensions: MPB, DFTM, WSBW, BRUST, DFB)"
	rm -f IEStubOnly.out IEStubOnly.sum
	-../../bin/FVS --variant=ie --keywordfile=IEStubOnly.key
	@echo "Test IEStubOnly ended"

IECoreOptions :
	@echo "Test IECoreOptions (MOD13 core options: DEBUG, SVS, CHEAPO, labels, THINQFA)"
	rm -f IECoreOptions.out IECoreOptions.sum fort.13
	-../../bin/FVS --variant=ie --keywordfile=IECoreOptions.key
	@echo "Test IECoreOptions ended"

IEFireTables :
	@echo "Test IEFireTables (FIX02: fire tables without printed reports)"
	rm -f IEFireTables.db IEFireTables.out IEFireTables.sum
	-../../bin/FVS --variant=ie --keywordfile=IEFireTables.key
	@echo "Test IEFireTables ended"

IEFix03 :
	@echo "Test IEFix03 (FIX03: bugs 29, 100 and 103)"
	rm -f IEFix03.db IEFix03.out IEFix03.sum
	-../../bin/FVS --variant=ie --keywordfile=IEFix03.key
	@echo "Test IEFix03 ended"

IEFix04 :
	@echo "Test IEFix04 (FIX04: bugs 88, 106, 108, 121 and 123)"
	rm -f IEFix04.db IEFix04.out IEFix04.sum
	-../../bin/FVS --variant=ie --keywordfile=IEFix04.key
	@echo "Test IEFix04 ended"

IEFix05 :
	@echo "Test IEFix05 (FIX05: bug 15)"
	rm -f IEFix05.db IEFix05.out IEFix05.sum IEFix05.trl
	-../../bin/FVS --variant=ie --keywordfile=IEFix05.key
	@echo "Test IEFix05 ended"

IEFix07 :
	@echo "Test IEFix07 (FIX07: straight run, then stop in 2010 and restart)"
	rm -f IEFix07.db IEFix07.out IEFix07.sum IEFix07_full.sum IEFix07_full.out IEFix07.stop IEFix07.fst
	-../../bin/FVS --variant=ie --keywordfile=IEFix07.key
	-grep -v "\-999" IEFix07.sum > IEFix07_full.sum
	-mv IEFix07.out IEFix07_full.out
	rm -f IEFix07.db
	-../../bin/FVS --variant=ie --keywordfile=IEFix07.key --stoppoint=4,2010,IEFix07.stop
	-../../bin/FVS --variant=ie --restart=IEFix07.stop
	-grep -v "\-999" IEFix07.sum > IEFix07.tmp
	-diff -w IEFix07_full.sum IEFix07.tmp
	rm -f IEFix07.tmp
	@echo "Test IEFix07 ended"

IEFix08 :
	@echo "Test IEFix08 (FIX08: bugs 66 and 137)"
	rm -f IEFix08.db IEFix08.out IEFix08.sum
	-../../bin/FVS --variant=ie --keywordfile=IEFix08.key
	@echo "Test IEFix08 ended"

IEFix08a :
	@echo "Test IEFix08a (FIX08a: bugs 130 and 138)"
	rm -f IEFix08a.db IEFix08a.out IEFix08a.sum
	-../../bin/FVS --variant=ie --keywordfile=IEFix08a.key
	@echo "Test IEFix08a ended"

IEFix10 :
	@echo "Test IEFix10 (FIX10: bug 152)"
	rm -f IEFix10.db IEFix10.out IEFix10.sum
	-../../bin/FVS --variant=ie --keywordfile=IEFix10.key
	@echo "Test IEFix10 ended"

IEFix11 :
	@echo "Test IEFix11 (FIX11: bugs 154 to 158)"
	rm -f IEFix11.out IEFix11.sum
	-../../bin/FVS --variant=ie --keywordfile=IEFix11.key
	@echo "Test IEFix11 ended"

clean : 
#	remove calibStats files
	rm -rfv calibStats_dump.txt calibStats.db calibStats.out 
#	remove ccadj files
	rm -rfv ccadj.out ccadj.sum
#	remove Clim files
	rm -rfv Clim.db.txt Clim.out ClimOut.db
#	remove climate files
	rm -rfv climate.out climate.stop climate.sum 
#	remove compress files
	rm -rfv compress.out
#	remove DBReportTest files
	rm -rfv DBReportTest_dump.txt DBReportTest.db DBReportTest.out DBReportTest.sng
#	remove ffe_svs files
	rm -rfv ffe_svs.out ffe_svs.sng ffe_svs.stop ffe_svs.sum 
#	remove fire files
	rm -rfv fireTest_db_dump.txt fireTest.out fireTest.sng
#	remove FVS files
	rm -rfv FVSieFireOutput.db FVSieOut.db FVSOut.db
#	remove ie files
	rm -rfv ie_db_dump.txt ie.out 
#	remove iet01 files
	rm -rfv iet01.out iet01.sum iet01.trl iet01_out.db iet01_db_dump.txt
#	remove iet02 files
	rm -rfv iet02_db_dump.txt iet02.stop 
#	remove iet03 files
	rm -rfv iet03.out iet03.sng iet03.stop iet03.sum 
#	remove Econ files
	rm -rfv EconDB_Out.db EconDB_Out.dump EconDB.out EconDB.trl
#	remove Nested AddFile files
	rm -rfv NestedOut.db NestedAddFile.out NestedAddFile.sum NestedAddFile.trl NestedAddFile.chp
#	remove test files
	rm -rfv EconDB_Out.db EconDB_Out.dump EconDB.out EconDB.trl

