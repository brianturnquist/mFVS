
all : cat01 cat02 CAExtStubs CARegen CAMistletoe CAFix12

cat01 : 
	@echo Test cat01, basic functionality 
	../../bin/FVS --variant=ca --keywordfile=cat01.key
	grep -v "\-999" cat01.sum      > cat01.tmp
	grep -v "\-999" cat01.sum.save > cat01.tmp.save
	-diff -w cat01.tmp cat01.tmp.save
	rm cat01.tmp cat01.tmp.save
	@echo Test cat01 ended
	
cat02 : 
	@echo Test cat02, stop/restart
	../../bin/FVS --variant=ca --keywordfile=cat01.key --stoppoint=2,2040,cat.stop
	../../bin/FVS --variant=ca --restart=cat.stop
	grep -v "\-999" cat01.sum      > cat01.tmp
	grep -v "\-999" cat01.sum.save > cat01.tmp.save
	-diff -w cat01.tmp cat01.tmp.save
	rm cat01.tmp cat01.tmp.save
	@echo Test cat02 ended

CAExtStubs :
	@echo "Test CAExtStubs (SP08 + MOD14 stubs: root disease, ORGANON)"
	rm -f CAExtStubs.db CAExtStubs.out CAExtStubs.sum
	-../../bin/FVS --variant=ca --keywordfile=CAExtStubs.key
	@echo "Test CAExtStubs ended"

CARegen :
	@echo "Test CARegen (SP09 + MOD14: partial establishment model, planting and sprouting)"
	rm -f CARegen.out CARegen.sum
	-../../bin/FVS --variant=ca --keywordfile=CARegen.key
	@echo "Test CARegen ended"

CAMistletoe :
	@echo "Test CAMistletoe (FIX02: bug 4)"
	rm -f CAMistletoe.db CAMistletoe.out CAMistletoe.sum
	-../../bin/FVS --variant=ca --keywordfile=CAMistletoe.key
	@echo "Test CAMistletoe ended"

CAFix12 :
	@echo "Test CAFix12 (FIX12: bug 159)"
	rm -f CAFix12.db CAFix12.out CAFix12.sum
	-../../bin/FVS --variant=ca --keywordfile=CAFix12.key
	@echo "Test CAFix12 ended"

clean : 
	rm -rfv cat.stop cat01.out cat01.sng cat01.sum FVS_Data.db FVSOut.db
