
all : snt01 snt02 sndb SNFix04 SNFix05

snt01 : 
	@echo Test snt01, basic functionality 
	../../bin/FVS --variant=sn --keywordfile=snt01.key
	grep -v "\-999" snt01.sum      > snt01.tmp
	grep -v "\-999" snt01.sum.save > snt01.tmp.save
	-diff -w snt01.tmp snt01.tmp.save
	rm snt01.tmp snt01.tmp.save
	@echo Test snt01 ended
	
snt02 : 
	@echo Test snt02, stop/restart, output should match snt01
	../../bin/FVS --variant=sn --keywordfile=snt01.key --stoppoint=2,2020,snt.stop
	../../bin/FVS --variant=sn --restart=snt.stop
	grep -v "\-999" snt01.sum      > snt01.tmp
	grep -v "\-999" snt01.sum.save > snt01.tmp.save
	-diff -w snt01.tmp snt01.tmp.save
	rm snt01.tmp snt01.tmp.save
	@echo Test snt02 ended
		 
sndb : 
	@echo sn variant database read and write, tests a lot of tables
	rm -f snout.db
	../../bin/FVS --variant=sn --keywordfile=sn.key
	sqlite3 snout.db < snTablesTest.sql > snout.txt
	diff -w snout.txt snout.txt.save

SNFix04 :
	@echo "Test SNFix04 (FIX04: bug 6)"
	rm -f SNFix04.db SNFix04.out SNFix04.sum
	-../../bin/FVS --variant=sn --keywordfile=SNFix04.key
	@echo "Test SNFix04 ended"

SNFix05 :
	@echo "Test SNFix05 (FIX05: bug 41)"
	rm -f SNFix05.db SNFix05.out SNFix05.sum SNFix05.trl
	-../../bin/FVS --variant=sn --keywordfile=SNFix05.key
	@echo "Test SNFix05 ended"

clean : 
	rm -rfv sn.out sn.sng snout.db snout.db.sum snout.txt
	rm -rfv snt.stop snt01.out snt01.sng snt01.sum snt01.trl FVS_Data.db FVSOut.db