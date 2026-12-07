
all : cst01 cst02 CSExtStubs CSRegen CSFireType CSFix05

cst01 : 
	@echo Test cst01, basic functionality 
	../../bin/FVS --variant=cs --keywordfile=cst01.key
	grep -v "\-999" cst01.sum      > cst01.tmp
	grep -v "\-999" cst01.sum.save > cst01.tmp.save
	-diff -w cst01.tmp cst01.tmp.save
	rm cst01.tmp cst01.tmp.save
	@echo Test cst01 ended

cst02 :
	@echo Test cst02, stop/restart, output should match cst01
	../../bin/FVS --variant=cs --keywordfile=cst01.key --stoppoint=2,2040,cst.stop
	../../bin/FVS --variant=cs --restart=cst.stop
	grep -v "\-999" cst01.sum      > cst01.tmp
	grep -v "\-999" cst01.sum.save > cst01.tmp.save
	-diff -w cst01.tmp cst01.tmp.save
	rm cst01.tmp cst01.tmp.save
	@echo Test cst02 ended

CSExtStubs :
	@echo "Test CSExtStubs (SP08 + MOD14 stubs: climate, cover, mistletoe, root disease, ORGANON)"
	rm -f CSExtStubs.db CSExtStubs.out CSExtStubs.sum
	-../../bin/FVS --variant=cs --keywordfile=CSExtStubs.key
	@echo "Test CSExtStubs ended"

CSRegen :
	@echo "Test CSRegen (SP09 + MOD14: partial establishment model, planting and sprouting)"
	rm -f CSRegen.out CSRegen.sum
	-../../bin/FVS --variant=cs --keywordfile=CSRegen.key
	@echo "Test CSRegen ended"

CSFireType :
	@echo "Test CSFireType (FIX03: bug 102)"
	rm -f CSFireType.db CSFireType.out CSFireType.sum
	-../../bin/FVS --variant=cs --keywordfile=CSFireType.key
	@echo "Test CSFireType ended"

CSFix05 :
	@echo "Test CSFix05 (FIX05: bug 41)"
	rm -f CSFix05.db CSFix05.out CSFix05.sum CSFix05.trl
	-../../bin/FVS --variant=cs --keywordfile=CSFix05.key
	@echo "Test CSFix05 ended"

clean : 
	rm -rfv cst.stop cst01.out cst01.sng cst01.sum FVS_Data.db FVSOut.db
