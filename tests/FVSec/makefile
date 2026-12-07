
all : ect01 ect02 ECRegen ECFix05

ect01 : 
	@echo Test ect01, basic functionality 
	../../bin/FVS --variant=ec --keywordfile=ect01.key
	grep -v "\-999" ect01.sum      > ect01.tmp
	grep -v "\-999" ect01.sum.save > ect01.tmp.save
	-diff -w ect01.tmp ect01.tmp.save
	rm ect01.tmp ect01.tmp.save
	@echo Test ect01 ended
	
ect02 : 
	@echo Test ect02, stop/restart, output should match ect01
	../../bin/FVS --variant=ec --keywordfile=ect01.key --stoppoint=2,2040,ect.stop
	../../bin/FVS --variant=ec --restart=ect.stop
	grep -v "\-999" ect01.sum      > ect01.tmp
	grep -v "\-999" ect01.sum.save > ect01.tmp.save
	-diff -w ect01.tmp ect01.tmp.save
	rm ect01.tmp ect01.tmp.save
	@echo Test ect02 ended

ECRegen :
	@echo "Test ECRegen (SP09 + MOD14: partial establishment model, planting and sprouting)"
	rm -f ECRegen.out ECRegen.sum
	-../../bin/FVS --variant=ec --keywordfile=ECRegen.key
	@echo "Test ECRegen ended"

ECFix05 :
	@echo "Test ECFix05 (FIX05: bug 115)"
	rm -f ECFix05.db ECFix05.out ECFix05.sum ECFix05.trl
	-../../bin/FVS --variant=ec --keywordfile=ECFix05.key
	@echo "Test ECFix05 ended"

clean : 
	rm -rfv ect.stop ect01.out ect01.sng ect01.sum FVS_Data.db FVSOut.db