
all : akt01 akt02 AKExtStubs AKRegen

akt01 : 
	@echo Test akt01, basic functionality 
	../../bin/FVS --variant=ak --keywordfile=akt01.key
	grep -v "\-999" akt01.sum      > akt01.tmp
	grep -v "\-999" akt01.sum.save > akt01.tmp.save
	-diff -w akt01.tmp akt01.tmp.save
	rm akt01.tmp akt01.tmp.save
	@echo Test akt01 ended

akt02 : 
	@echo Test akt02, stop/restart, should get same answer as akt01
	../../bin/FVS --variant=ak --keywordfile=akt01.key --stoppoint=2,2040,akt.stop
	../../bin/FVS --variant=ak --restart=akt.stop
	grep -v "\-999" akt01.sum      > akt01.tmp
	grep -v "\-999" akt01.sum.save > akt01.tmp.save
	-diff -w akt01.tmp akt01.tmp.save
	rm akt01.tmp akt01.tmp.save
	@echo Test akt02 ended

AKExtStubs :
	@echo "Test AKExtStubs (SP08 + MOD14 stubs: climate, root disease, ORGANON)"
	rm -f AKExtStubs.db AKExtStubs.out AKExtStubs.sum
	-../../bin/FVS --variant=ak --keywordfile=AKExtStubs.key
	@echo "Test AKExtStubs ended"

AKRegen :
	@echo "Test AKRegen (SP09 + MOD14: full establishment model, tallies and sprouting)"
	rm -f AKRegen.out AKRegen.sum
	-../../bin/FVS --variant=ak --keywordfile=AKRegen.key
	@echo "Test AKRegen ended"

clean : 
	rm -rfv akt.stop akt01.out akt01.sng akt01.sum FVS_Data.db FVSOut.db
