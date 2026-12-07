
all : pnt01 pnt02 PNRegen PNFix05

pnt01 : 
	@echo Test pnt01, basic functionality 
	../../bin/FVS --variant=pn --keywordfile=pnt01.key
	grep -v "\-999" pnt01.sum      > pnt01.tmp
	grep -v "\-999" pnt01.sum.save > pnt01.tmp.save
	-diff -w pnt01.tmp pnt01.tmp.save
	rm pnt01.tmp pnt01.tmp.save
	@echo Test pnt01 ended
	
pnt02 : 
	@echo Test pnt02, stop/restart, output should match pnt01
	../../bin/FVS --variant=pn --keywordfile=pnt01.key --stoppoint=2,2040,pnt.stop
	../../bin/FVS --variant=pn --restart=pnt.stop
	grep -v "\-999" pnt01.sum      > pnt01.tmp
	grep -v "\-999" pnt01.sum.save > pnt01.tmp.save
	-diff -w pnt01.tmp pnt01.tmp.save
	rm pnt01.tmp pnt01.tmp.save
	@echo Test pnt02 ended

PNRegen :
	@echo "Test PNRegen (SP09 + MOD14: partial establishment model, planting and sprouting)"
	rm -f PNRegen.out PNRegen.sum
	-../../bin/FVS --variant=pn --keywordfile=PNRegen.key
	@echo "Test PNRegen ended"

PNFix05 :
	@echo "Test PNFix05 (FIX05: bugs 16 and 33)"
	rm -f PNFix05.db PNFix05.out PNFix05.sum PNFix05.trl
	-../../bin/FVS --variant=pn --keywordfile=PNFix05.key
	@echo "Test PNFix05 ended"

clean : 
	rm -rfv pnt.stop pnt01.out pnt01.sng pnt01.sum FVS_Data.db FVSOut.db