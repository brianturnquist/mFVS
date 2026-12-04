
all : nct01 nct02 ffe NCRegen

nct01 : 
	@echo Test nct01, basic functionality 
	-../../bin/FVS --variant=nc --keywordfile=nct01.key
	grep -v "\-999" nct01.sum      > nct01.tmp
	grep -v "\-999" nct01.sum.save > nct01.tmp.save
	-diff -w nct01.tmp nct01.tmp.save
	rm nct01.tmp nct01.tmp.save
	@echo Test nct01 ended

nct02 : 
	@echo Test nct02, stop/restart, output should match nct01
	-../../bin/FVS --variant=nc --keywordfile=nct01.key --stoppoint=2,2020,nct.stop
	-../../bin/FVS --variant=nc --restart=nct.stop
	grep -v "\-999" nct01.sum      > nct01.tmp
	grep -v "\-999" nct01.sum.save > nct01.tmp.save
	-diff -w nct01.tmp nct01.tmp.save
	rm nct01.tmp nct01.tmp.save
	@echo Test nct02 ended
		 
ffe : 
	@echo Test ffe
	-../../bin/FVS --variant=nc --keywordfile=ffe.key
	grep -v "\-999" ffe.sum      > ffe.tmp
	grep -v "\-999" ffe.sum.save > ffe.tmp.save
	-diff -w ffe.tmp ffe.tmp.save
	rm ffe.tmp ffe.tmp.save
	@echo Test ffe ended

NCRegen :
	@echo "Test NCRegen (SP09 + MOD14: partial establishment model, planting and sprouting)"
	rm -f NCRegen.out NCRegen.sum
	-../../bin/FVS --variant=nc --keywordfile=NCRegen.key
	@echo "Test NCRegen ended"

clean : 
	rm -rfv nct.stop nct01.out nct01.sng nct01.sum FVS_Data.db FVSOut.db
	rm -rfv ffe.out ffe.sng ffe.sum
