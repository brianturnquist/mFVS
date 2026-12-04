
all : ktt01 ktt02 KTRegen

ktt01 : 
	@echo Test ktt01, basic functionality 
	../../bin/FVS --variant=kt --keywordfile=ktt01.key
	grep -v "\-999" ktt01.sum      > ktt01.tmp
	grep -v "\-999" ktt01.sum.save > ktt01.tmp.save
	-diff -w ktt01.tmp ktt01.tmp.save
	rm ktt01.tmp ktt01.tmp.save
	@echo Test ktt01 ended

ktt02 : 
	@echo Test ktt02, stop/restart, output should match ktt01
	../../bin/FVS --variant=kt --keywordfile=ktt01.key --stoppoint=2,2040,ktt.stop
	../../bin/FVS --variant=kt --restart=ktt.stop
	grep -v "\-999" ktt01.sum      > ktt01.tmp
	grep -v "\-999" ktt01.sum.save > ktt01.tmp.save
	-diff -w ktt01.tmp ktt01.tmp.save
	rm ktt01.tmp ktt01.tmp.save
	@echo Test ktt02 ended

KTRegen :
	@echo "Test KTRegen (SP09 + MOD14: full establishment model, tallies and sprouting)"
	rm -f KTRegen.out KTRegen.sum
	-../../bin/FVS --variant=kt --keywordfile=KTRegen.key
	@echo "Test KTRegen ended"

clean : 
	rm -rfv ktt.stop ktt01.out ktt01.sng ktt01.sum FVS_Data.db FVSOut.db

