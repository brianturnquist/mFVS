
all : lst01 lst02 LSRegen LSFix10 LSFix12

lst01 : 
	@echo Test lst01, basic functionality 
	../../bin/FVS --variant=ls --keywordfile=lst01.key
	grep -v "\-999" lst01.sum      > lst01.tmp
	grep -v "\-999" lst01.sum.save > lst01.tmp.save
	-diff -w lst01.tmp lst01.tmp.save
	rm lst01.tmp lst01.tmp.save
	@echo Test lst01 ended
	
 
lst02 : 
	@echo Test lst02, stop/restart, output should match lst01
	../../bin/FVS --variant=ls --keywordfile=lst01.key --stoppoint=2,2040,lst.stop
	../../bin/FVS --variant=ls --restart=lst.stop
	grep -v "\-999" lst01.sum      > lst01.tmp
	grep -v "\-999" lst01.sum.save > lst01.tmp.save
	-diff -w lst01.tmp lst01.tmp.save
	rm lst01.tmp lst01.tmp.save
	@echo Test lst02 ended

LSRegen :
	@echo "Test LSRegen (SP09 + MOD14: partial establishment model, planting and sprouting)"
	rm -f LSRegen.out LSRegen.sum
	-../../bin/FVS --variant=ls --keywordfile=LSRegen.key
	@echo "Test LSRegen ended"

LSFix10 :
	@echo "Test LSFix10 (FIX10: bug 150)"
	rm -f LSFix10.db LSFix10.out LSFix10.sum
	-../../bin/FVS --variant=ls --keywordfile=LSFix10.key
	@echo "Test LSFix10 ended"

LSFix12 :
	@echo "Test LSFix12 (FIX12: bug 159)"
	rm -f LSFix12.db LSFix12.out LSFix12.sum
	-../../bin/FVS --variant=ls --keywordfile=LSFix12.key
	@echo "Test LSFix12 ended"

clean : 
	rm -rfv lst.stop lst01.out lst01.sng lst01.sum FVS_Data.db FVSOut.db
