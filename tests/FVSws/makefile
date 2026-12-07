
all : wst01 wst02 WSRegen WSMistletoe

wst01 : 
	@echo Test wst01, basic functionality 
	../../bin/FVS --variant=ws --keywordfile=wst01.key
	grep -v "\-999" wst01.sum      > wst01.tmp
	grep -v "\-999" wst01.sum.save > wst01.tmp.save
	-diff -w wst01.tmp wst01.tmp.save
	rm wst01.tmp wst01.tmp.save
	@echo Test wst01 ended

wst02 : 
	@echo Test wst02, stop/restart, output should match wst01
	../../bin/FVS --variant=ws --keywordfile=wst01.key --stoppoint=2,2040,wst.stop
	../../bin/FVS --variant=ws --restart=wst.stop
	grep -v "\-999" wst01.sum      > wst01.tmp
	grep -v "\-999" wst01.sum.save > wst01.tmp.save
	-diff -w wst01.tmp wst01.tmp.save
	rm wst01.tmp wst01.tmp.save
	@echo Test wst02 ended

WSRegen :
	@echo "Test WSRegen (SP09 + MOD14: partial establishment model, planting and sprouting)"
	rm -f WSRegen.out WSRegen.sum
	-../../bin/FVS --variant=ws --keywordfile=WSRegen.key
	@echo "Test WSRegen ended"

WSMistletoe :
	@echo "Test WSMistletoe (FIX02: bug 4)"
	rm -f WSMistletoe.db WSMistletoe.out WSMistletoe.sum
	-../../bin/FVS --variant=ws --keywordfile=WSMistletoe.key
	@echo "Test WSMistletoe ended"

clean:
	rm -rfv wst.stop wst01.out wst01.sng wst01.sum FVS_Data.db FVSOut.db