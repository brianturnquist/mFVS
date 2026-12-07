
all : wct01 wct02 WCRegen WCFix05

wct01 : 
	@echo Test wct01, basic functionality 
	../../bin/FVS --variant=wc --keywordfile=wct01.key
	grep -v "\-999" wct01.sum      > wct01.tmp
	grep -v "\-999" wct01.sum.save > wct01.tmp.save
	-diff -w wct01.tmp wct01.tmp.save
	rm wct01.tmp wct01.tmp.save
	@echo Test wct01 ended

wct02 : 
	@echo Test wct02, stop/restart, output should match wct01
	../../bin/FVS --variant=wc --keywordfile=wct01.key --stoppoint=2,2040,wct.stop
	../../bin/FVS --variant=wc --restart=wct.stop
	grep -v "\-999" wct01.sum      > wct01.tmp
	grep -v "\-999" wct01.sum.save > wct01.tmp.save
	-diff -w wct01.tmp wct01.tmp.save
	rm wct01.tmp wct01.tmp.save
	@echo Test wct02 ended

WCRegen :
	@echo "Test WCRegen (SP09 + MOD14: partial establishment model, planting and sprouting)"
	rm -f WCRegen.out WCRegen.sum
	-../../bin/FVS --variant=wc --keywordfile=WCRegen.key
	@echo "Test WCRegen ended"

WCFix05 :
	@echo "Test WCFix05 (FIX05: bugs 16 and 33)"
	rm -f WCFix05.db WCFix05.out WCFix05.sum WCFix05.trl
	-../../bin/FVS --variant=wc --keywordfile=WCFix05.key
	@echo "Test WCFix05 ended"

clean:
	rm -rfv wct.stop wct01.out wct01.sng wct01.sum FVS_Data.db FVSOut.db