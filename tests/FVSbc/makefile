# $Id: makefile 734 2013-03-22 22:39:10Z ncrookston.fs@gmail.com $

all : StandStructure YSM-SkyRanch BCRestart BCVolume BCVoleqnumInvalid BCBiocontrol BCLimit BCExtStubs BCStubOnly BCFire BCFix03 BCFix06 BCFix08 BCFix08b BCFix10 BCFix11

StandStructure :
	@echo "Test StandStructure (4 stands)"
	rm -f FVS-BC.Stand.Structure.Out.db
	rm -f StandStructure.out
	rm -f StandStructure.sng
	-../../bin/FVS --variant=bc --keywordfile=StandStructure.key
	grep -v "\-999" StandStructure.sum      > StandStructure.tmp
	grep -v "\-999" StandStructure.sum.save > StandStructure.tmp.save
	-diff -w StandStructure.tmp StandStructure.tmp.save
	rm StandStructure.tmp StandStructure.tmp.save
	@echo "StandStructure output DB dump"
	rm -f StandStructureDBdump.txt
	-sqlite3 FVS-BC.Stand.Structure.Out.db ".tables" > StandStructureDBdump.txt
	@echo "FVS_Cases" >> StandStructureDBdump.txt
	-sqlite3 FVS-BC.Stand.Structure.Out.db ".header on" ".mode csv" \
  "select StandID \
   from FVS_Cases" >> StandStructureDBdump.txt
	@echo "FVS_Compute" >> StandStructureDBdump.txt
	-sqlite3 FVS-BC.Stand.Structure.Out.db ".header on" ".mode csv" \
  "select StandID,Year,round(SMVOL,2),round(MDVOL,2),round(LGVOL,2) \
   from FVS_Compute" >> StandStructureDBdump.txt
	@echo "FVS_Down_Wood_Vol_Metric" >> StandStructureDBdump.txt
	-sqlite3 FVS-BC.Stand.Structure.Out.db ".header on" ".mode csv" \
  "select StandID,Year,round(DWD_Volume_Total_Hard,2), \
   round(DWD_Volume_Total_Soft,2) \
   from FVS_Down_Wood_Vol_Metric" >> StandStructureDBdump.txt
	@echo "FVS_Fuels_Metric" >> StandStructureDBdump.txt
	-sqlite3 FVS-BC.Stand.Structure.Out.db ".header on" ".mode csv" \
  "select StandID,Year,round(Surface_Litter,2), \
   round(Surface_Duff,2),round(Surface_Total,2), \
   round(Standing_Total,2),round(Total_Biomass,2),round(Total_Consumed,2), \
   round(Biomass_Removed,2) \
   from FVS_Fuels_Metric" >> StandStructureDBdump.txt
	@echo "FVS_PotFire" >> StandStructureDBdump.txt
	-sqlite3 FVS-BC.Stand.Structure.Out.db ".header on" ".mode csv" \
  "select StandID,Year,round(Surf_Flame_Sev,2),round(Surf_Flame_Mod,2), \
   round(Tot_Flame_Sev,2),round(Tot_Flame_Mod,2), \
   Fire_Type_Sev,Fire_Type_Mod, \
   round(PTorch_Sev,2),round(PTorch_Mod,2), \
   round(Torch_Index,2),round(Crown_Index,2), \
   Canopy_Ht,round(Canopy_Density,2), \
   Fuel_Mod1,Fuel_Mod2,Fuel_Mod3,Fuel_Mod4, \
   Fuel_Wt1,Fuel_Wt2,Fuel_Wt3,Fuel_Wt4 \
   from FVS_PotFire_Metric" >> StandStructureDBdump.txt
	@echo "FVS_PotFire_Cond" >> StandStructureDBdump.txt
	-sqlite3 FVS-BC.Stand.Structure.Out.db ".header on" ".mode csv" \
  "select StandID,Fire_Condition,round(Wind_Speed,2),Temperature, \
   round(One_Hr_Moisture,2),round(Ten_Hr_Moisture,2), \
   round(Hundred_Hr_Moisture,2),round(Thousand_Hr_Moisture,2), \
   round(Duff_Moisture,2),round(Live_Woody_Moisture,2), \
   round(Live_Herb_Moisture,2) \
   from FVS_PotFire_Cond_Metric" >> StandStructureDBdump.txt
	@echo "FVS_SnagDet" >> StandStructureDBdump.txt
	-sqlite3 FVS-BC.Stand.Structure.Out.db ".header on" ".mode csv" \
  "select StandID,Year,SpeciesFVS,SpeciesPLANTS,SpeciesFIA,DBH_Class, \
   round(Death_DBH,2), \
   round(Current_Ht_Hard,2),round(Current_Ht_Soft,2), \
   round(Current_Vol_Hard,2),round(Current_Vol_Soft,2), \
   round(Total_Volume,2),Year_Died, \
   round(Density_Hard,2),round(Density_Soft,2),round(Density_Total,2) \
   from FVS_SnagDet_Metric" >> StandStructureDBdump.txt
	@echo "FVS_SnagSum" >> StandStructureDBdump.txt
	-sqlite3 FVS-BC.Stand.Structure.Out.db ".header on" ".mode csv" \
  "select StandID,Year, \
   round(Hard_snags_class1,2), \
   round(Hard_snags_class2,2), \
   round(Hard_snags_class3,2), \
   round(Hard_snags_class4,2), \
   round(Hard_snags_class5,2), \
   round(Hard_snags_class6,2), \
   round(Hard_snags_total,2), \
   round(Soft_snags_class1,2), \
   round(Soft_snags_class2,2), \
   round(Soft_snags_class3,2), \
   round(Soft_snags_class4,2), \
   round(Soft_snags_class5,2), \
   round(Soft_snags_class6,2), \
   round(Soft_snags_total,2), \
   round(Hard_soft_snags_total,2) \
   from FVS_SnagSum_Metric" >> StandStructureDBdump.txt
	@echo "FVS_Summary_Metric" >> StandStructureDBdump.txt
	-sqlite3 FVS-BC.Stand.Structure.Out.db ".header on" ".mode csv" \
  "select count(*) \
   from FVS_Summary_Metric" >> StandStructureDBdump.txt
	-diff -w StandStructureDBdump.txt StandStructureDBdump.txt.save

	@echo "Test StandStructure (4 stands) ended"

YSM-SkyRanch :
	@echo "Test YSM-SkyRanch (15 stands)"
	rm -f FVS-BC.YSM-SkyRanch.Out.db
	rm -f YSM-SkyRanch.out YSM-SkyRanch.sum
	-../../bin/FVS --variant=bc --keywordfile=YSM-SkyRanch.key
	grep -v "\-999" YSM-SkyRanch.sum      > YSM-SkyRanch.tmp
	grep -v "\-999" YSM-SkyRanch.sum.save > YSM-SkyRanch.tmp.save
	-diff -w YSM-SkyRanch.tmp YSM-SkyRanch.tmp.save
	rm YSM-SkyRanch.tmp YSM-SkyRanch.tmp.save
	@echo "YSM-SkyRanch output DB dump"
	rm -f YSM-SkyRanchDBdump.txt
	-sqlite3 FVS-BC.YSM-SkyRanch.Out.db ".tables" > YSM-SkyRanchDBdump.txt
	@echo "FVS_Cases" >> YSM-SkyRanchDBdump.txt
	-sqlite3 FVS-BC.YSM-SkyRanch.Out.db ".header on" ".mode csv" \
  "select StandID \
   from FVS_Cases" >> YSM-SkyRanchDBdump.txt
	@echo "FVS_DM_Spp_Sum_Metric" >> YSM-SkyRanchDBdump.txt
	-sqlite3 FVS-BC.YSM-SkyRanch.Out.db ".header on" ".mode csv" \
  "select StandID,Year,SpeciesFVS,round(Mean_DMR,2),round(Mean_DMI,2), \
   Inf_TPH,Mort_TPH,Inf_TPH_Pct,Mort_TPH_Pct,Stnd_TPH_Pct \
   from FVS_DM_Spp_Sum_Metric" >> YSM-SkyRanchDBdump.txt
	@echo "FVS_DM_Stnd_Sum_Metric" >> YSM-SkyRanchDBdump.txt
	-sqlite3 FVS-BC.YSM-SkyRanch.Out.db ".header on" ".mode csv" \
  "select StandID,Year,Age,Stnd_TPH,Stnd_BA,Stnd_Vol,Inf_TPH,Inf_BA, \
   Mort_TPH,Mort_BA,round(Mean_DMR,2),round(Mean_DMI,2) \
   from FVS_DM_Stnd_Sum_Metric" >> YSM-SkyRanchDBdump.txt
	@echo "FVS_DM_Sz_Sum_Metric" >> YSM-SkyRanchDBdump.txt
	-sqlite3 FVS-BC.YSM-SkyRanch.Out.db ".header on" ".mode csv" \
  "select StandID,Year,Type, \
   round('0-5cm',2),round('5-10cm',2),round('10-15cm',2),round('15-20cm',2), \
   round('20-25cm',2),round('25-30cm',2),round('30-35cm',2),round('35-40cm',2), \
   round('40-45cm',2),round(gt45cm,2) \
   from FVS_DM_Sz_Sum_Metric" >> YSM-SkyRanchDBdump.txt
	@echo "FVS_Summary_Metric" >> YSM-SkyRanchDBdump.txt
	-sqlite3 FVS-BC.YSM-SkyRanch.Out.db ".header on" ".mode csv" \
  "select StandID,Year,Age,TPH,BA,SDI,CCF,round(QMD,2),round(MAI,2) \
   from FVS_Summary_Metric" >> YSM-SkyRanchDBdump.txt
	-diff -w YSM-SkyRanchDBdump.txt YSM-SkyRanchDBdump.txt.save

	@echo "Test YSM-SkyRanch (15 stands) ended"

# SP19 focused Canadian decks. Outputs are compared by tests/parity/check_suite.py.

BCRestart :
	@echo "Test BCRestart (straight run, then stop in 2034 and restart)"
	rm -f BCRestart.db BCRestart_full.db BCRestart.out BCRestart_full.out BCRestart.sum BCRestart_full.sum BCRestart.stop
	-../../bin/FVS --variant=bc --keywordfile=BCRestart.key
	-mv BCRestart.sum BCRestart_full.sum
	-mv BCRestart.out BCRestart_full.out
	-mv BCRestart.db BCRestart_full.db
	-../../bin/FVS --variant=bc --keywordfile=BCRestart.key --stoppoint=2,2034,BCRestart.stop
	-../../bin/FVS --variant=bc --restart=BCRestart.stop
	grep -v "\-999" BCRestart_full.sum > BCRestart_full.tmp
	grep -v "\-999" BCRestart.sum > BCRestart.tmp
	-diff -w BCRestart_full.tmp BCRestart.tmp
	rm -f BCRestart_full.tmp BCRestart.tmp
	@echo "Test BCRestart ended"

BCVolume :
	@echo "Test BCVolume (valid VOLEQNUM, MCDEFECT)"
	rm -f BCVolume.db BCVolume.out BCVolume.sum
	-../../bin/FVS --variant=bc --keywordfile=BCVolume.key
	@echo "Test BCVolume ended"

BCVoleqnumInvalid :
	@echo "Test BCVoleqnumInvalid (bug 47)"
	rm -f BCVoleqnumInvalid.out BCVoleqnumInvalid.sum
	-../../bin/FVS --variant=bc --keywordfile=BCVoleqnumInvalid.key
	@echo "Test BCVoleqnumInvalid ended"

BCBiocontrol :
	@echo "Test BCBiocontrol (bug 28)"
	rm -f BCBiocontrol.db BCBiocontrol.out BCBiocontrol.sum
	-../../bin/FVS --variant=bc --keywordfile=BCBiocontrol.key
	@echo "Test BCBiocontrol ended"

BCLimit :
	@echo "Test BCLimit (3920 and 1680 tree records; BCLIM1 stopped in 2028 and restarted)"
	rm -f BCLimit.db BCLimitOut.db BCLimit.out BCLimit.sum BCLimitRestart.db BCLimitRestart.out BCLimitRestart.sum BCLimitRestart.stop
	sqlite3 BCLimit.db "ATTACH 'FVS-BC.YSM-SkyRanch.db' AS s; CREATE TABLE FVS_StandInit AS SELECT * FROM s.FVS_StandInit WHERE Stand_ID = 'YSM029-246' UNION ALL SELECT * FROM s.FVS_StandInit WHERE Stand_ID = 'YSM029-246'; UPDATE FVS_StandInit SET Stand_ID = 'BCLIM' || rowid, Stand_CN = 'BCLIM' || rowid; CREATE TABLE FVS_TreeInit AS SELECT * FROM s.FVS_TreeInit WHERE 0; INSERT INTO FVS_TreeInit SELECT t.* FROM s.FVS_TreeInit t, (WITH RECURSIVE r(k) AS (SELECT 1 UNION ALL SELECT k+1 FROM r WHERE k<70) SELECT k FROM r) WHERE t.Stand_ID = 'YSM029-246' ORDER BY k, t.Tree_ID; UPDATE FVS_TreeInit SET Stand_ID = 'BCLIM1', Stand_CN = 'BCLIM1', Tree_ID = rowid, Tree_Count = Tree_Count/70.0 WHERE Stand_ID = 'YSM029-246'; INSERT INTO FVS_TreeInit SELECT t.* FROM s.FVS_TreeInit t, (WITH RECURSIVE r(k) AS (SELECT 1 UNION ALL SELECT k+1 FROM r WHERE k<30) SELECT k FROM r) WHERE t.Stand_ID = 'YSM029-246' ORDER BY k, t.Tree_ID; UPDATE FVS_TreeInit SET Stand_ID = 'BCLIM2', Stand_CN = 'BCLIM2', Tree_ID = rowid - 3920, Tree_Count = Tree_Count/30.0 WHERE Stand_ID = 'YSM029-246';"
	-../../bin/FVS --variant=bc --keywordfile=BCLimit.key
	-../../bin/FVS --variant=bc --keywordfile=BCLimitRestart.key --stoppoint=2,2028,BCLimitRestart.stop
	-../../bin/FVS --variant=bc --restart=BCLimitRestart.stop
	@echo "Test BCLimit ended"

BCExtStubs :
	@echo "Test BCExtStubs (SP08 + MOD14 stubs: cover, economics, fertilization, ORGANON)"
	rm -f BCExtStubs.db BCExtStubs.out BCExtStubs.sum
	-../../bin/FVS --variant=bc --keywordfile=BCExtStubs.key
	@echo "Test BCExtStubs ended"

BCStubOnly :
	@echo "Test BCStubOnly (MOD14 stub-only extensions: MPB, DFTM, WSBW, BRUST, DFB)"
	rm -f BCStubOnly.out BCStubOnly.sum BCStubOnly.db
	-../../bin/FVS --variant=bc --keywordfile=BCStubOnly.key
	@echo "Test BCStubOnly ended"

BCFire :
	@echo "Test BCFire (FIX02: bugs 24, 25 and 116)"
	rm -f BCFire.db BCFire.out BCFire.sum
	-../../bin/FVS --variant=bc --keywordfile=BCFire.key
	@echo "Test BCFire ended"

BCFix03 :
	@echo "Test BCFix03 (FIX03: bugs 26, 101 and 103)"
	rm -f BCFix03.db BCFix03.fst BCFix03.out BCFix03.sum
	-../../bin/FVS --variant=bc --keywordfile=BCFix03.key
	@echo "Test BCFix03 ended"

BCFix06 :
	@echo "Test BCFix06 (FIX06: bugs 27, 32, 113 and 125)"
	rm -f BCFix06In.db BCFix06.db BCFix06.out BCFix06.sum BCFix06.sng
	sqlite3 BCFix06In.db "ATTACH 'FVS-BC.YSM-SkyRanch.db' AS s; CREATE TABLE FVS_StandInit AS SELECT * FROM s.FVS_StandInit WHERE Stand_ID = 'YSM029-264'; CREATE TABLE FVS_TreeInit AS SELECT * FROM s.FVS_TreeInit WHERE Stand_ID = 'YSM029-264'; UPDATE FVS_StandInit SET Ecoregion = 'NEL-MSdk/01', Basal_Area_Factor = 4.5, Num_Plots = 5; UPDATE FVS_TreeInit SET Plot_ID = 1 + rowid % 5, DBH = 5.0 * (1 + rowid % 10), Ht = NULL, DG = NULL, HTG = NULL, Tree_Count = 1;"
	-../../bin/FVS --variant=bc --keywordfile=BCFix06.key
	@echo "Test BCFix06 ended"

BCFix08 :
	@echo "Test BCFix08 (FIX08: bug 66)"
	rm -f BCFix08In.db BCFix08.db BCFix08.out BCFix08.sum
	sqlite3 BCFix08In.db "ATTACH 'FVS-BC.YSM-SkyRanch.db' AS s; CREATE TABLE FVS_StandInit AS SELECT * FROM s.FVS_StandInit WHERE Stand_ID = 'YSM029-264'; CREATE TABLE FVS_TreeInit AS SELECT * FROM s.FVS_TreeInit WHERE Stand_ID = 'YSM029-264'; UPDATE FVS_StandInit SET Stand_ID = 'O''Brien'; UPDATE FVS_TreeInit SET Stand_ID = 'O''Brien';"
	-../../bin/FVS --variant=bc --keywordfile=BCFix08.key
	@echo "Test BCFix08 ended"

BCFix08b :
	@echo "Test BCFix08b (FIX08b: bug 139)"
	rm -f BCFix08b.db BCFix08b.out BCFix08b.sum
	-../../bin/FVS --variant=bc --keywordfile=BCFix08b.key
	@echo "Test BCFix08b ended"

BCFix10 :
	@echo "Test BCFix10 (FIX10: bugs 146, 148 and 149)"
	rm -f BCFix10.db BCFix10.out BCFix10.sum BCFix10.fst CFIMdebug.txt
	-../../bin/FVS --variant=bc --keywordfile=BCFix10.key
	@echo "Test BCFix10 ended"

BCFix11 :
	@echo "Test BCFix11 (FIX11: bugs 153 to 155)"
	rm -f BCFix11.out BCFix11.sum
	-../../bin/FVS --variant=bc --keywordfile=BCFix11.key
	@echo "Test BCFix11 ended"

clean:
# Do nothing, no rule