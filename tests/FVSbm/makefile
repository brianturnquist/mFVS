
all : bmt01 bmt02 BMRegen BMFix12

bmt01 : 
	@echo Test bmt01, basic functionality 
	../../bin/FVS --variant=bm --keywordfile=bmt01.key
	grep -v "\-999" bmt01.sum      > bmt01.tmp
	grep -v "\-999" bmt01.sum.save > bmt01.tmp.save
	-diff -w bmt01.tmp bmt01.tmp.save
	rm bmt01.tmp bmt01.tmp.save
	@echo Test bmt01 ended


bmt02 : 
	@echo Test bmt02, stop/restart
	../../bin/FVS --variant=bm --keywordfile=bmt01.key --stoppoint=2,2040,bmt.stop
	../../bin/FVS --variant=bm --restart=bmt.stop
	grep -v "\-999" bmt01.sum      > bmt01.tmp
	grep -v "\-999" bmt01.sum.save > bmt01.tmp.save
	-diff -w bmt01.tmp bmt01.tmp.save
	rm bmt01.tmp bmt01.tmp.save
	@echo Test bmt02 ended

BMRegen :
	@echo "Test BMRegen (SP09 + MOD14: partial establishment model, planting and sprouting)"
	rm -f BMRegen.out BMRegen.sum
	-../../bin/FVS --variant=bm --keywordfile=BMRegen.key
	@echo "Test BMRegen ended"

BMFix12 :
	@echo "Test BMFix12 (FIX12: bug 159)"
	rm -f BMFix12.db BMFix12.out BMFix12.sum
	-../../bin/FVS --variant=bm --keywordfile=BMFix12.key
	@echo "Test BMFix12 ended"

clean : 
	rm -rfv bmt.stop bmt01.out bmt01.sng bmt01.sum FVS_Data.db FVSOut.db
