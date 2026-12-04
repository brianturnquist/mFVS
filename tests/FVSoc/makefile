
all : oct01 oct02 OCRegen


oct01 : 
	@echo Test oct01, basic functionality 
	../../bin/FVS --variant=oc --keywordfile=oct01.key
	grep -v "\-999" oct01.sum      > oct01.tmp
	grep -v "\-999" oct01.sum.save > oct01.tmp.save
	-diff -w oct01.tmp oct01.tmp.save
	rm oct01.tmp oct01.tmp.save
	@echo Test oct01 ended
	
oct02 : 
	@echo Test oct02, stop/restart
	../../bin/FVS --variant=oc --keywordfile=oct01.key --stoppoint=2,2020,oct.stop
	../../bin/FVS --variant=oc --restart=oct.stop
	grep -v "\-999" oct01.sum      > oct01.tmp
	grep -v "\-999" oct01.sum.save > oct01.tmp.save
	-diff -w oct01.tmp oct01.tmp.save
	rm oct01.tmp oct01.tmp.save
	@echo Test oct02 ended

OCRegen :
	@echo "Test OCRegen (SP09 + MOD14: partial establishment model, planting and sprouting)"
	rm -f OCRegen.out OCRegen.sum
	-../../bin/FVS --variant=oc --keywordfile=OCRegen.key
	@echo "Test OCRegen ended"

clean : 
	rm -rfv oct.stop oct01.out oct01.sng oct01.sum FVS_Data.db FVSOut.db
