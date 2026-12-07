
all : emt01 emt02 EMRegen EMFix05

emt01 : 
	@echo Test emt01, basic functionality 
	../../bin/FVS --variant=em --keywordfile=emt01.key
	grep -v "\-999" emt01.sum      > emt01.tmp
	grep -v "\-999" emt01.sum.save > emt01.tmp.save
	-diff -w emt01.tmp emt01.tmp.save
	rm emt01.tmp emt01.tmp.save
	@echo Test emt01 ended

emt02 : 
	@echo Test emt02, stop/restart, output should match emt01
	../../bin/FVS --variant=em --keywordfile=emt01.key --stoppoint=2,2040,emt.stop
	../../bin/FVS --variant=em --restart=emt.stop
	grep -v "\-999" emt01.sum      > emt01.tmp
	grep -v "\-999" emt01.sum.save > emt01.tmp.save
	-diff -w emt01.tmp emt01.tmp.save
	rm emt01.tmp emt01.tmp.save
	@echo Test emt02 ended

EMRegen :
	@echo "Test EMRegen (SP09 + MOD14: full establishment model, tallies and sprouting)"
	rm -f EMRegen.out EMRegen.sum
	-../../bin/FVS --variant=em --keywordfile=EMRegen.key
	@echo "Test EMRegen ended"

EMFix05 :
	@echo "Test EMFix05 (FIX05: bug 15)"
	rm -f EMFix05.db EMFix05.out EMFix05.sum EMFix05.trl
	-../../bin/FVS --variant=em --keywordfile=EMFix05.key
	@echo "Test EMFix05 ended"

clean : 
	rm -rfv emt.stop emt01.out emt01.sng emt01.sum FVS_Data.db FVSOut.db