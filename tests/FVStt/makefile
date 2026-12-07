
all : ttt01 ttt02 TTDeadCrown

ttt01 : 
	@echo Test ttt01, basic functionality 
	../../bin/FVS --variant=tt --keywordfile=ttt01.key
	grep -v "\-999" ttt01.sum      > ttt01.tmp
	grep -v "\-999" ttt01.sum.save > ttt01.tmp.save
	-diff -w ttt01.tmp ttt01.tmp.save
	rm ttt01.tmp ttt01.tmp.save
	@echo Test ttt01 ended

ttt02 : 
	@echo Test ttt02, stop/restart, output should match ttt01
	../../bin/FVS --variant=tt --keywordfile=ttt01.key --stoppoint=2,2040,ttt.stop
	../../bin/FVS --variant=tt --restart=ttt.stop
	grep -v "\-999" ttt01.sum      > ttt01.tmp
	grep -v "\-999" ttt01.sum.save > ttt01.tmp.save
	-diff -w ttt01.tmp ttt01.tmp.save
	rm ttt01.tmp ttt01.tmp.save
	@echo Test ttt02 ended

TTDeadCrown :
	@echo "Test TTDeadCrown (FIX03: bug 104)"
	rm -f TTDeadCrown.out TTDeadCrown.sum TTDeadCrown.trl
	-../../bin/FVS --variant=tt --keywordfile=TTDeadCrown.key
	@echo "Test TTDeadCrown ended"

clean:
	rm -rfv ttt.stop ttt01.out ttt01.sng ttt01.sum FVS_Data.db FVSOut.db