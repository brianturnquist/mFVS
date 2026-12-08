# $Id: makefile 734 2013-03-22 22:39:10Z ncrookston.fs@gmail.com $

all : Hardwood ONFocused ONRestart ONLimit ONCrnmult ONExtStubs ONStubOnly ONGevorkiantz ONNatcrs ONFix03 ONFix04 ONFix05 ONFix06 ONFix09

Hardwood :
	@echo "Test Hardwood (1 stands)"
	rm -f FVSOutHardwood.db
	rm -f Hardwood.out Hardwood.sng Hardwood.trl
	-../../bin/FVS --variant=on --keywordfile=Hardwood.key
	grep -v "\-999" Hardwood.sum      > Hardwood.tmp
	grep -v "\-999" Hardwood.sum.save > Hardwood.tmp.save
	-diff -w Hardwood.tmp Hardwood.tmp.save
	rm Hardwood.tmp Hardwood.tmp.save
	@echo "Hardwood output DB dump"
	rm -f FVSOutHardwoodDBdump.txt
	@echo "Hardwood output DB dump" > FVSOutHardwoodDBdump.txt
	-sqlite3 FVSOutHardwood.db ".tables" >> FVSOutHardwoodDBdump.txt
	@echo "FVS_Cases" >> FVSOutHardwoodDBdump.txt
	-sqlite3 FVSOutHardwood.db ".header on" ".mode csv" \
  "select StandID \
   from FVS_Cases" >> FVSOutHardwoodDBdump.txt
	@echo "FVS_Summary_East_Metric" >> FVSOutHardwoodDBdump.txt
	-sqlite3 FVSOutHardwood.db ".header on" ".mode col" \
  "select count(*)  \
   from FVS_Summary_East_Metric" >> FVSOutHardwoodDBdump.txt
	@echo "---FVS_CutList_East_Metric---" >> FVSOutHardwoodDBdump.txt
	-sqlite3 FVSOutHardwood.db ".header on" ".mode csv" \
  "select count(*) \
   from FVS_CutList_East_Metric" >> FVSOutHardwoodDBdump.txt
	-sqlite3 FVSOutHardwood.db ".header on" ".mode csv" \
  "select SpeciesFVS, count(SpeciesFVS), round(sum(TPH),2) \
   from FVS_CutList_East_Metric \
   group by SpeciesFVS \
   order by SpeciesFVS" >> FVSOutHardwoodDBdump.txt
	@echo "---FVS_TreeList_East_Metric---" >> FVSOutHardwoodDBdump.txt
	-sqlite3 FVSOutHardwood.db ".header on" ".mode csv" \
  "select count(*) \
   from FVS_TreeList_East_Metric" >> FVSOutHardwoodDBdump.txt
	-sqlite3 FVSOutHardwood.db ".header on" ".mode csv" \
  "select SpeciesFVS, count(SpeciesFVS), round(sum(TPH),2) \
   from FVS_TreeList_East_Metric \
   group by SpeciesFVS \
   order by SpeciesFVS" >> FVSOutHardwoodDBdump.txt
	@echo "---End of DB dump---" >> FVSOutHardwoodDBdump.txt
	-diff -w FVSOutHardwoodDBdump.txt FVSOutHardwoodDBdump.txt.save
	@echo "Test Hardwood (1 stand) ended"

# SP19 focused Canadian decks. Outputs are compared by tests/parity/check_suite.py.

ONFocused :
	@echo "Test ONFocused (2 stands, fire and volume options)"
	rm -f ONFocused.db ONFocused.out ONFocused.sum ONFocused.sng ONFocused.trl
	-../../bin/FVS --variant=on --keywordfile=ONFocused.key
	@echo "Test ONFocused ended"

ONRestart :
	@echo "Test ONRestart (straight run, then stop in 2019 and restart)"
	rm -f ONRestart.db ONRestart_full.db ONRestart.out ONRestart_full.out ONRestart.sum ONRestart_full.sum ONRestart.stop
	-../../bin/FVS --variant=on --keywordfile=ONRestart.key
	-mv ONRestart.sum ONRestart_full.sum
	-mv ONRestart.out ONRestart_full.out
	-mv ONRestart.db ONRestart_full.db
	-../../bin/FVS --variant=on --keywordfile=ONRestart.key --stoppoint=2,2019,ONRestart.stop
	-../../bin/FVS --variant=on --restart=ONRestart.stop
	grep -v "\-999" ONRestart_full.sum > ONRestart_full.tmp
	grep -v "\-999" ONRestart.sum > ONRestart.tmp
	-diff -w ONRestart_full.tmp ONRestart.tmp
	rm -f ONRestart_full.tmp ONRestart.tmp
	@echo "Test ONRestart ended"

ONLimit :
	@echo "Test ONLimit (5828 tree records; then stopped in 2019 and restarted)"
	rm -f ONLimit.db ONLimitOut.db ONLimit.out ONLimit.sum
	sqlite3 ONLimit.db "ATTACH 'FVSDataHardwood.db' AS s;   CREATE TABLE FVS_StandInit AS SELECT * FROM s.FVS_StandInit;   CREATE TABLE FVS_TreeInit AS SELECT t.* FROM s.FVS_TreeInit t,   (WITH RECURSIVE r(k) AS (SELECT 1 UNION ALL SELECT k+1 FROM r WHERE k<62) SELECT k FROM r)   ORDER BY k, t.Tree_ID;   UPDATE FVS_TreeInit SET Tree_ID = rowid, Tree_Count = Tree_Count/62.0;"
	-../../bin/FVS --variant=on --keywordfile=ONLimit.key
	rm -f ONLimitRestartOut.db ONLimitRestart.out ONLimitRestart.sum ONLimitRestart.stop
	-../../bin/FVS --variant=on --keywordfile=ONLimitRestart.key --stoppoint=2,2019,ONLimitRestart.stop
	-../../bin/FVS --variant=on --restart=ONLimitRestart.stop
	@echo "Test ONLimit ended"

ONCrnmult :
	@echo "Test ONCrnmult (bug 44)"
	rm -f ONCrnmult.db ONCrnmult.out ONCrnmult.sum
	-../../bin/FVS --variant=on --keywordfile=ONCrnmult.key
	@echo "Test ONCrnmult ended"

ONExtStubs :
	@echo "Test ONExtStubs (SP08 + MOD14 stubs: climate, cover, mistletoe, root disease, economics, fertilization, ORGANON)"
	rm -f ONExtStubs.db ONExtStubs.out ONExtStubs.sum
	-../../bin/FVS --variant=on --keywordfile=ONExtStubs.key
	@echo "Test ONExtStubs ended"

ONStubOnly :
	@echo "Test ONStubOnly (MOD14 stub-only extensions: MPB, DFTM, WSBW, BRUST, DFB)"
	rm -f ONStubOnly.db ONStubOnly.out ONStubOnly.sum
	-../../bin/FVS --variant=on --keywordfile=ONStubOnly.key
	@echo "Test ONStubOnly ended"

ONGevorkiantz :
	@echo "Test ONGevorkiantz (SP12 / bug 75: volume method 5 through OCFVOL and OBFVOL)"
	rm -f ONGevorkiantz.db ONGevorkiantz.out ONGevorkiantz.sum ONGevorkiantz.sng
	-../../bin/FVS --variant=on --keywordfile=ONGevorkiantz.key
	@echo "Test ONGevorkiantz ended"

ONNatcrs :
	@echo "Test ONNatcrs (SP12: volume method 6 through NATCRS_ARGS13 and the FMSVOL adapter)"
	rm -f ONNatcrs.db ONNatcrs.out ONNatcrs.sum ONNatcrs.sng
	-../../bin/FVS --variant=on --keywordfile=ONNatcrs.key
	@echo "Test ONNatcrs ended"

ONFix03 :
	@echo "Test ONFix03 (FIX03: bugs 26, 29, 100 and 101)"
	rm -f ONFix03.db ONFix03.fst ONFix03.out ONFix03.sum
	-../../bin/FVS --variant=on --keywordfile=ONFix03.key
	@echo "Test ONFix03 ended"

ONFix04 :
	@echo "Test ONFix04 (FIX04: bugs 106 and 110)"
	rm -f ONFix04.db ONFix04.out ONFix04.sum
	-../../bin/FVS --variant=on --keywordfile=ONFix04.key
	@echo "Test ONFix04 ended"

ONFix05 :
	@echo "Test ONFix05 (FIX05: bugs 34 and 43)"
	rm -f ONFix05.db ONFix05.out ONFix05.sum ONFix05.trl
	-../../bin/FVS --variant=on --keywordfile=ONFix05.key
	@echo "Test ONFix05 ended"

ONFix06 :
	@echo "Test ONFix06 (FIX06: bugs 21, 23, 32, 48, 120 and 125)"
	rm -f ONFix06In.db ONFix06.db ONFix06.out ONFix06.sum ONFix06.sng
	sqlite3 ONFix06In.db "ATTACH 'FVSDataHardwood.db' AS s; CREATE TABLE FVS_StandInit AS SELECT * FROM s.FVS_StandInit WHERE Stand_ID = 'LD3001'; CREATE TABLE FVS_TreeInit AS SELECT * FROM s.FVS_TreeInit WHERE Stand_ID = 'LD3001'; UPDATE FVS_StandInit SET Basal_Area_Factor = 4.5, Num_Plots = 8; UPDATE FVS_TreeInit SET Plot_ID = 1 + rowid % 8, Tree_Count = 1;"
	-../../bin/FVS --variant=on --keywordfile=ONFix06.key
	@echo "Test ONFix06 ended"

ONFix09 :
	@echo "Test ONFix09 (FIX09: bug 143)"
	rm -f ONFix09.db ONFix09.out ONFix09.sum
	-../../bin/FVS --variant=on --keywordfile=ONFix09.key
	@echo "Test ONFix09 ended"
