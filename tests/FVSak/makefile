
all : akt01 akt02 AKExtStubs AKRegen AKVolumeDate test_symbolic_ops_allfunc test_symbolic_ops_negative AKFix05 AKFix07 AKFix12

akt01 : 
	@echo Test akt01, basic functionality 
	../../bin/FVS --variant=ak --keywordfile=akt01.key
	grep -v "\-999" akt01.sum      > akt01.tmp
	grep -v "\-999" akt01.sum.save > akt01.tmp.save
	-diff -w -s akt01.tmp akt01.tmp.save
	rm akt01.tmp akt01.tmp.save
	@echo Test akt01 ended

akt02 : 
	@echo Test akt02, stop/restart, should get same answer as akt01
	../../bin/FVS --variant=ak --keywordfile=akt01.key --stoppoint=2,2040,akt.stop
	../../bin/FVS --variant=ak --restart=akt.stop
	grep -v "\-999" akt01.sum      > akt01.tmp
	grep -v "\-999" akt01.sum.save > akt01.tmp.save
	-diff -w -s akt01.tmp akt01.tmp.save
	rm akt01.tmp akt01.tmp.save
	@echo Test akt02 ended

AKExtStubs :
	@echo "Test AKExtStubs (SP08 + MOD14 stubs: climate, root disease, ORGANON)"
	rm -f AKExtStubs.db AKExtStubs.out AKExtStubs.sum
	-../../bin/FVS --variant=ak --keywordfile=AKExtStubs.key
	@echo "Test AKExtStubs ended"

AKRegen :
	@echo "Test AKRegen (SP09 + MOD14: full establishment model, tallies and sprouting)"
	rm -f AKRegen.out AKRegen.sum
	-../../bin/FVS --variant=ak --keywordfile=AKRegen.key
	@echo "Test AKRegen ended"

AKVolumeDate :
	@echo "Test AKVolumeDate (FIX02: bug 107)"
	rm -f AKVolumeDate.db AKVolumeDate.out AKVolumeDate.sum
	-../../bin/FVS --variant=ak --keywordfile=AKVolumeDate.key
	@echo "Test AKVolumeDate ended"

test_symbolic_ops_allfunc :
	@echo "Test test_symbolic_ops_allfunc (FIX02: symbolic operators, USFS deck)"
	rm -f test_symbolic_ops.db test_symbolic_ops_allfunc.out test_symbolic_ops_allfunc.sum
	-../../bin/FVS --variant=ak --keywordfile=test_symbolic_ops_allfunc.key
	@echo "Test test_symbolic_ops_allfunc ended"

test_symbolic_ops_negative :
	@echo "Test test_symbolic_ops_negative (FIX02: malformed symbolic operators, USFS deck)"
	rm -f test_symbolic_ops_negative.out test_symbolic_ops_negative.sum
	-../../bin/FVS --variant=ak --keywordfile=test_symbolic_ops_negative.key
	@echo "Test test_symbolic_ops_negative ended"

AKFix05 :
	@echo "Test AKFix05 (FIX05: bug 118)"
	rm -f AKFix05.db AKFix05.out AKFix05.sum AKFix05.trl
	-../../bin/FVS --variant=ak --keywordfile=AKFix05.key
	@echo "Test AKFix05 ended"

AKFix07 :
	@echo "Test AKFix07 (FIX07: straight run, then stop in 2020 and restart)"
	rm -f AKFix07.db AKFix07.out AKFix07.sum AKFix07_full.sum AKFix07_full.out AKFix07.stop
	-../../bin/FVS --variant=ak --keywordfile=AKFix07.key
	-grep -v "\-999" AKFix07.sum > AKFix07_full.sum
	-mv AKFix07.out AKFix07_full.out
	rm -f AKFix07.db
	-../../bin/FVS --variant=ak --keywordfile=AKFix07.key --stoppoint=2,2020,AKFix07.stop
	-../../bin/FVS --variant=ak --restart=AKFix07.stop
	-grep -v "\-999" AKFix07.sum > AKFix07.tmp
	-diff -w AKFix07_full.sum AKFix07.tmp
	rm -f AKFix07.tmp
	@echo "Test AKFix07 ended"

AKFix12 :
	@echo "Test AKFix12 (FIX12: bug 159)"
	rm -f AKFix12.db AKFix12.out AKFix12.sum
	-../../bin/FVS --variant=ak --keywordfile=AKFix12.key
	@echo "Test AKFix12 ended"

clean : 
	rm -rfv akt.stop akt01.out akt01.sng akt01.sum FVS_Data.db FVSOut.db
