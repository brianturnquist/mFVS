
all : cit01 cit02 CIRegen CIFix05 CIFix12

cit01 : 
	@echo Test cit01, basic functionality 
	../../bin/FVS --variant=ci --keywordfile=cit01.key
	grep -v "\-999" cit01.sum      > cit01.tmp
	grep -v "\-999" cit01.sum.save > cit01.tmp.save
	-diff -w cit01.tmp cit01.tmp.save
	rm cit01.tmp cit01.tmp.save
	@echo Test cit01 ended

cit02 : 
	@echo Test cit02, stop/restart
	../../bin/FVS --variant=ci --keywordfile=cit01.key --stoppoint=2,2040,cit.stop
	../../bin/FVS --variant=ci --restart=cit.stop
	grep -v "\-999" cit01.sum      > cit01.tmp
	grep -v "\-999" cit01.sum.save > cit01.tmp.save
	-diff -w cit01.tmp cit01.tmp.save
	rm cit01.tmp cit01.tmp.save
	@echo Test cit02 ended

CIRegen :
	@echo "Test CIRegen (SP09 + MOD14: full establishment model, tallies and sprouting)"
	rm -f CIRegen.out CIRegen.sum
	-../../bin/FVS --variant=ci --keywordfile=CIRegen.key
	@echo "Test CIRegen ended"

CIFix05 :
	@echo "Test CIFix05 (FIX05: bug 15)"
	rm -f CIFix05.db CIFix05.out CIFix05.sum CIFix05.trl
	-../../bin/FVS --variant=ci --keywordfile=CIFix05.key
	@echo "Test CIFix05 ended"

CIFix12 :
	@echo "Test CIFix12 (FIX12: bug 159)"
	rm -f CIFix12.db CIFix12.out CIFix12.sum
	-../../bin/FVS --variant=ci --keywordfile=CIFix12.key
	@echo "Test CIFix12 ended"

clean : 
	rm -rfv cit.stop cit01.out cit01.sng cit01.sum FVS_Data.db FVSOut.db
