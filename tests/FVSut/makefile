
all : utt01 utt02 UTFix05

utt01 : 
	@echo Test utt01, basic functionality 
	../../bin/FVS --variant=ut --keywordfile=utt01.key
	grep -v "\-999" utt01.sum      > utt01.tmp
	grep -v "\-999" utt01.sum.save > utt01.tmp.save
	-diff -w utt01.tmp utt01.tmp.save
	rm utt01.tmp utt01.tmp.save
	@echo Test utt01 ended

utt02 : 
	@echo Test utt02, stop/restart, output should match utt01
	../../bin/FVS --variant=ut --keywordfile=utt01.key --stoppoint=2,2040,utt.stop
	../../bin/FVS --variant=ut --restart=utt.stop
	grep -v "\-999" utt01.sum      > utt01.tmp
	grep -v "\-999" utt01.sum.save > utt01.tmp.save
	-diff -w utt01.tmp utt01.tmp.save
	rm utt01.tmp utt01.tmp.save
	@echo Test utt02 ended

UTFix05 :
	@echo "Test UTFix05 (FIX05: bug 15)"
	rm -f UTFix05.db UTFix05.out UTFix05.sum UTFix05.trl
	-../../bin/FVS --variant=ut --keywordfile=UTFix05.key
	@echo "Test UTFix05 ended"

clean:
	rm -rfv utt.stop utt01.out utt01.sng utt01.sum FVS_Data.db FVSOut.db