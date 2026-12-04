#all : opt01
all : opt01 opt02 OPRegen

opt01 : 
	@echo Test opt01, basic functionality 
	-../../bin/FVS --variant=op --keywordfile=opt01.key
	grep -v "\-999" opt01.sum      > opt01.tmp
	grep -v "\-999" opt01.sum.save > opt01.tmp.save
	-diff -w opt01.tmp opt01.tmp.save
	rm opt01.tmp opt01.tmp.save
	@echo Test opt01 ended
	
opt02 : 
	@echo Test opt02, stop/restart, output should match opt01
	-../../bin/FVS --variant=op --keywordfile=opt01.key --stoppoint=2,2020,opt.stop
	-../../bin/FVS --variant=op --restart=opt.stop
	grep -v "\-999" opt01.sum      > opt01.tmp
	grep -v "\-999" opt01.sum.save > opt01.tmp.save
	-diff -w opt01.tmp opt01.tmp.save
	rm opt01.tmp opt01.tmp.save
	@echo Test opt02 ended

OPRegen :
	@echo "Test OPRegen (SP09 + MOD14: partial establishment model, planting and sprouting)"
	rm -f OPRegen.out OPRegen.sum
	-../../bin/FVS --variant=op --keywordfile=OPRegen.key
	@echo "Test OPRegen ended"

clean : 
	rm -rfv opt.stop opt01.out opt01.sng opt01.sum FVS_Data.db FVSOut.db