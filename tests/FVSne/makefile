
all : net01 net02 NERegen NEFixedType NEFix05

net01 : 
	@echo Test net01, basic functionality 
	../../bin/FVS --variant=ne --keywordfile=net01.key
	grep -v "\-999" net01.sum      > net01.tmp
	grep -v "\-999" net01.sum.save > net01.tmp.save
	-diff -w net01.tmp net01.tmp.save
	rm net01.tmp net01.tmp.save
	@echo Test net01 ended
	
net02 : 
	@echo Test net02, stop/restart, output should match net01
	../../bin/FVS --variant=ne --keywordfile=net01.key --stoppoint=2,2040,net.stop
	../../bin/FVS --variant=ne --restart=net.stop
	grep -v "\-999" net01.sum      > net01.tmp
	grep -v "\-999" net01.sum.save > net01.tmp.save
	-diff -w net01.tmp net01.tmp.save
	rm net01.tmp net01.tmp.save
	@echo Test net02 ended

NERegen :
	@echo "Test NERegen (SP09 + MOD14: partial establishment model, planting and sprouting)"
	rm -f NERegen.out NERegen.sum
	-../../bin/FVS --variant=ne --keywordfile=NERegen.key
	@echo "Test NERegen ended"

NEFixedType :
	@echo "Test NEFixedType (FIX03: bug 111)"
	rm -f NEFixedType.db NEFixedType.out NEFixedType.sum
	-../../bin/FVS --variant=ne --keywordfile=NEFixedType.key
	@echo "Test NEFixedType ended"

NEFix05 :
	@echo "Test NEFix05 (FIX05: bug 64)"
	rm -f NEFix05.db NEFix05.out NEFix05.sum NEFix05.trl
	-../../bin/FVS --variant=ne --keywordfile=NEFix05.key
	@echo "Test NEFix05 ended"

clean : 
	rm -rfv net.stop net01.out net01.sng net01.sum FVS_Data.db FVSOut.db

