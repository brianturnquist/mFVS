!==============================================!
!   Translate the habitat or plant community   !
!==============================================!
! BM, EC, LS, PN and WC use one list of plant association codes. CA, NC and SO
! have a Region 5 and a Region 6 list, chosen by forest. TT, UT and WS use one
! list of habitat types and accept an unknown type. The other variants have
! separate HABTYP routines.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: 5d725206 (MRG04e).
!   HABTYP_BM  bm/habtyp.f  BM
!   HABTYP_CA  ca/habtyp.f  CA, OC
!   HABTYP_EC  ec/habtyp.f  EC
!   HABTYP_LS  ls/habtyp.f  LS
!   HABTYP_NC  nc/habtyp.f  NC
!   HABTYP_PN  pn/habtyp.f  OP, PN
!   HABTYP_SO  so/habtyp.f  SO
!   HABTYP_UT  ut/habtyp.f  TT, UT
!   HABTYP_WC  wc/habtyp.f  WC
!   HABTYP_WS  ws/habtyp.f  WS
module HABTYP_FAMILY_MOD
  implicit none
  private
  public :: HABTYP_FAMILY

  ! Plant association codes.
  character(len=8), parameter :: PCOML_BM(92) = [&
       &'CAG111  ','CAG4    ','CDG111  ','CDG112  ','CDG121  ','CDS611  ','CDS622  ','CDS623  ',&
       &'CDS624  ','CDS634  ','CDS711  ','CDS722  ','CDS821  ','CEF221  ','CEF311  ','CEF331  ',&
       &'CEF411  ','CEM111  ','CEM221  ','CEM222  ','CEM311  ','CEM312  ','CES131  ','CES221  ',&
       &'CES311  ','CES314  ','CES315  ','CES411  ','CES414  ','CES415  ','CLF211  ','CLG211  ',&
       &'CLM112  ','CLM113  ','CLM114  ','CLM312  ','CLM313  ','CLM314  ','CLM911  ','CLS411  ',&
       &'CLS415  ','CLS416  ','CLS5    ','CLS511  ','CLS515  ','CLS6    ','CMS131  ','CMS231  ',&
       &'CPG111  ','CPG112  ','CPG131  ','CPG132  ','CPG221  ','CPG222  ','CPM111  ','CPS131  ',&
       &'CPS221  ','CPS222  ','CPS226  ','CPS232  ','CPS233  ','CPS234  ','CPS511  ','CPS522  ',&
       &'CPS523  ','CPS524  ','CPS525  ','CWC811  ','CWC812  ','CWF311  ','CWF312  ','CWF421  ',&
       &'CWF431  ','CWF512  ','CWF611  ','CWF612  ','CWG111  ','CWG112  ','CWG113  ','CWG211  ',&
       &'CWS211  ','CWS212  ','CWS321  ','CWS322  ','CWS412  ','CWS541  ','CWS811  ','CWS812  ',&
       &'CWS912  ','HQM121  ','HQM411  ','HQS221  ']

  character(len=8), parameter :: PCOML_EC(155) = [&
       &'CAG112  ','CAS311  ','CCF211  ','CCF212  ','CCF221  ','CCF222  ','CCS211  ','CCS311  ',&
       &'CDF411  ','CDG123  ','CDG131  ','CDG132  ','CDG134  ','CDG141  ','CDG311  ','CDG321  ',&
       &'CDG322  ','CDG323  ','CDS231  ','CDS241  ','CDS411  ','CDS412  ','CDS631  ','CDS632  ',&
       &'CDS633  ','CDS636  ','CDS637  ','CDS638  ','CDS639  ','CDS640  ','CDS653  ','CDS654  ',&
       &'CDS655  ','CDS661  ','CDS662  ','CDS673  ','CDS674  ','CDS675  ','CDS715  ','CDS716  ',&
       &'CDS811  ','CDS813  ','CDS814  ','CDS831  ','CDS832  ','CDS833  ','CEF111  ','CEF211  ',&
       &'CEF222  ','CEF421  ','CEF422  ','CEF423  ','CEF424  ','CEG121  ','CEG310  ','CEG311  ',&
       &'CEM211  ','CES111  ','CES113  ','CES210  ','CES211  ','CES213  ','CES312  ','CES313  ',&
       &'CES342  ','CES412  ','CES413  ','CES422  ','CES423  ','CES424  ','CES425  ','CES426  ',&
       &'CFF162  ','CFF254  ','CFS232  ','CFS233  ','CFS234  ','CFS542  ','CFS553  ','CFS556  ',&
       &'CFS558  ','CFS621  ','CHC311  ','CHF223  ','CHF311  ','CHF312  ','CHF313  ','CHF422  ',&
       &'CHF521  ','CHS142  ','CHS143  ','CHS144  ','CHS225  ','CHS226  ','CHS227  ','CHS411  ',&
       &'CHS711  ','CLS521  ','CMF131  ','CMG221  ','CMS121  ','CMS122  ','CMS256  ','CMS257  ',&
       &'CMS258  ','CMS259  ','CMS354  ','CMS355  ','CMS356  ','CPG141  ','CPG231  ','CPH211  ',&
       &'CPH212  ','CPS241  ','CWC511  ','CWF321  ','CWF444  ','CWF521  ','CWF522  ','CWF523  ',&
       &'CWF524  ','CWG121  ','CWG122  ','CWG123  ','CWG124  ','CWG125  ','CWS214  ','CWS221  ',&
       &'CWS222  ','CWS223  ','CWS224  ','CWS225  ','CWS226  ','CWS331  ','CWS332  ','CWS335  ',&
       &'CWS336  ','CWS337  ','CWS338  ','CWS421  ','CWS422  ','CWS531  ','CWS532  ','CWS533  ',&
       &'CWS534  ','CWS535  ','CWS536  ','CWS537  ','CWS551  ','CWS552  ','CWS553  ','CWS554  ',&
       &'CWS821  ','HQG111  ','HQS211  ']

  character(len=8), parameter :: PCOML_LS(63) = [&
       &'FDN12   ','FDN22   ','FDN32   ','FDN33   ','FDN43   ','FDC12   ','FDC23   ','FDC24   ',&
       &'FDC25   ','FDC34   ','MHN35   ','MHN44   ','MHN45   ','MHN46   ','MHN47   ','MHC26   ',&
       &'MHC36   ','MHC37   ','MHC47   ','FFN57   ','FFN67   ','WFN53   ','WFN55   ','WFN64   ',&
       &'WFS57   ','WFW54   ','FPN62   ','FPN63   ','FPN71   ','FPN72   ','FPN73   ','FPN81   ',&
       &'FPN82   ','FPS63   ','FPW63   ','APN80   ','APN81   ','APN90   ','APN91   ','CTN11   ',&
       &'CTN12   ','CTN24   ','CTN32   ','CTN42   ','CTU22   ','RON12   ','RON23   ','LKI32   ',&
       &'LKI43   ','LKI54   ','LKU32   ','LKU43   ','RVX32   ','RVX43   ','RVX54   ','OPN81   ',&
       &'OPN91   ','OPN92   ','OPN93   ','WMN82   ','MRN83   ','MRN93   ','MRU94   ']

  character(len=8), parameter :: PCOML_PN(75) = [&
       &'CDS221  ','CDS255  ','CDS651  ','CEF321  ','CES212  ','CES321  ','CES621  ','CFF111  ',&
       &'CFF211  ','CFF311  ','CFF611  ','CFF612  ','CFF911  ','CFS156  ','CFS211  ','CFS212  ',&
       &'CFS213  ','CFS214  ','CFS215  ','CFS217  ','CFS218  ','CFS219  ','CFS311  ','CFS611  ',&
       &'CFS612  ','CHF112  ','CHF121  ','CHF122  ','CHF131  ','CHF132  ','CHF211  ','CHF511  ',&
       &'CHF911  ','CHM111  ','CHS121  ','CHS122  ','CHS123  ','CHS131  ','CHS132  ','CHS133  ',&
       &'CHS134  ','CHS136  ','CHS137  ','CHS138  ','CHS139  ','CHS221  ','CHS222  ','CHS321  ',&
       &'CHS322  ','CHS323  ','CHS324  ','CHS331  ','CHS332  ','CHS333  ','CHS334  ','CHS335  ',&
       &'CHS421  ','CHS422  ','CHS423  ','CHS512  ','CHS521  ','CHS610  ','CHS621  ','CHS622  ',&
       &'CHS623  ','CHS624  ','CMS242  ','CSF111  ','CSF121  ','CSF321  ','CSS221  ','CSS321  ',&
       &'CSS521  ','CSS522  ','CSS621  ']

  character(len=8), parameter :: PCOML_WC(139) = [&
       &'CAF211  ','CAF311  ','CAG211  ','CAG311  ','CAG312  ','CAS211  ','CAS411  ','CDC711  ',&
       &'CDC712  ','CDC713  ','CDS211  ','CDS212  ','CDS213  ','CDS641  ','CFC251  ','CFC311  ',&
       &'CFF152  ','CFF153  ','CFF154  ','CFF250  ','CFF253  ','CFF312  ','CFF450  ','CFM111  ',&
       &'CFS110  ','CFS151  ','CFS152  ','CFS154  ','CFS216  ','CFS221  ','CFS222  ','CFS223  ',&
       &'CFS224  ','CFS225  ','CFS226  ','CFS229  ','CFS230  ','CFS231  ','CFS251  ','CFS252  ',&
       &'CFS253  ','CFS254  ','CFS255  ','CFS256  ','CFS257  ','CFS258  ','CFS259  ','CFS260  ',&
       &'CFS351  ','CFS352  ','CFS550  ','CFS551  ','CFS552  ','CFS554  ','CFS555  ','CFS651  ',&
       &'CFS652  ','CFS653  ','CFS654  ','CHC212  ','CHC213  ','CHF111  ','CHF123  ','CHF124  ',&
       &'CHF125  ','CHF133  ','CHF134  ','CHF135  ','CHF151  ','CHF221  ','CHF222  ','CHF250  ',&
       &'CHF321  ','CHF421  ','CHM121  ','CHS111  ','CHS113  ','CHS114  ','CHS124  ','CHS125  ',&
       &'CHS126  ','CHS127  ','CHS128  ','CHS129  ','CHS130  ','CHS135  ','CHS140  ','CHS141  ',&
       &'CHS223  ','CHS224  ','CHS251  ','CHS325  ','CHS326  ','CHS327  ','CHS328  ','CHS351  ',&
       &'CHS352  ','CHS353  ','CHS354  ','CHS355  ','CHS511  ','CHS513  ','CHS522  ','CHS523  ',&
       &'CHS524  ','CHS611  ','CHS612  ','CHS613  ','CHS614  ','CHS615  ','CHS625  ','CHS626  ',&
       &'CMF250  ','CMF251  ','CMS114  ','CMS210  ','CMS216  ','CMS218  ','CMS221  ','CMS223  ',&
       &'CMS241  ','CMS244  ','CMS245  ','CMS246  ','CMS250  ','CMS251  ','CMS252  ','CMS253  ',&
       &'CMS254  ','CMS255  ','CMS350  ','CMS351  ','CMS352  ','CMS353  ','CMS450  ','CMS612  ',&
       &'CWF211  ','CWS521  ','CWS522  ']

  ! Region 6 plant community codes. CA and NC use the same list.
  character(len=8), parameter :: PCOML_CA(90) = [&
       &'CDC411  ','CDC412  ','CDC421  ','CDC431  ','CDC432  ','CDC511  ','CDC521  ','CDF911  ',&
       &'CDH111  ','CDH112  ','CDH121  ','CDH131  ','CDH141  ','CDH142  ','CDH511  ','CDS111  ',&
       &'CDS112  ','CDS511  ','CDS521  ','CHC111  ','CHC412  ','CHC461  ','CHC611  ','CHH111  ',&
       &'CHH511  ','CHS131  ','CHS331  ','CMF211  ','CPC411  ','CPC511  ','CPG141  ','CPH411  ',&
       &'CPS321  ','CPS611  ','CQF111  ','CRF211  ','CRF311  ','CRH111  ','CRS211  ','CTH111  ',&
       &'CTH211  ','CTS111  ','CTS112  ','CTS211  ','CTS311  ','CWC221  ','CWC231  ','CWC232  ',&
       &'CWC233  ','CWC241  ','CWC521  ','CWC522  ','CWC523  ','CWC611  ','CWC612  ','CWC721  ',&
       &'CWC722  ','CWC723  ','CWC811  ','CWC911  ','CWF911  ','CWH312  ','CWH413  ','CWH511  ',&
       &'CWH521  ','CWH522  ','CWH531  ','CWS331  ','CWS523  ','HTC111  ','HTC211  ','HTC311  ',&
       &'HTC411  ','HTC412  ','HTH111  ','HTH112  ','HTH211  ','HTH311  ','HTS111  ','HTS112  ',&
       &'HTS221  ','HTS222  ','HTS223  ','HTS311  ','HTS312  ','HTS321  ','HTS331  ','HTS341  ',&
       &'HTS411  ','HTS511  ']

  character(len=8), parameter :: PCOML_SO(92) = [&
       &'CDS612  ','CDS613  ','CDS614  ','CEM111  ','CEM221  ','CEM222  ','CEM311  ','CEM312  ',&
       &'CLC111  ','CLC112  ','CLF111  ','CLG311  ','CLG313  ','CLG314  ','CLG315  ','CLG411  ',&
       &'CLG412  ','CLG413  ','CLG415  ','CLH111  ','CLM111  ','CLM112  ','CLM113  ','CLM114  ',&
       &'CLM211  ','CLM311  ','CLM312  ','CLM313  ','CLM314  ','CLM411  ','CLM911  ','CLS112  ',&
       &'CLS211  ','CLS212  ','CLS213  ','CLS214  ','CLS215  ','CLS216  ','CLS311  ','CLS412  ',&
       &'CLS413  ','CLS414  ','CLS911  ','CMS111  ','CPC211  ','CPF111  ','CPG212  ','CPH311  ',&
       &'CPS111  ','CPS112  ','CPS121  ','CPS211  ','CPS212  ','CPS213  ','CPS214  ','CPS215  ',&
       &'CPS216  ','CPS217  ','CPS218  ','CPS311  ','CPS312  ','CPS314  ','CPS511  ','CRG111  ',&
       &'CRS111  ','CRS112  ','CRS311  ','CWC111  ','CWC211  ','CWC212  ','CWC213  ','CWC215  ',&
       &'CWC311  ','CWC411  ','CWC412  ','CWC911  ','CWF431  ','CWH111  ','CWH112  ','CWH211  ',&
       &'CWM111  ','CWS112  ','CWS113  ','CWS114  ','CWS115  ','CWS116  ','CWS117  ','CWS312  ',&
       &'CWS313  ','HQM121  ','HQM411  ','HQS221  ']

  ! Region 5 habitat types, for CA, NC, SO and WS.
  character(len=8), parameter :: R5HABT(406) = [&
       &'43014   ','43015   ','43016   ','43017   ','43031   ','43061   ','43062   ','43063   ',&
       &'43064   ','43065   ','43066   ','43067   ','43071   ','43072   ','43073   ','43074   ',&
       &'43075   ','43076   ','43106   ','43153   ','43154   ','43156   ','43246   ','43247   ',&
       &'43261   ','43262   ','43263   ','43264   ','43265   ','43266   ','43272   ','43273   ',&
       &'43274   ','43275   ','43276   ','43282   ','43284   ','43285   ','43287   ','43288   ',&
       &'43289   ','43290   ','43291   ','43292   ','43293   ','43294   ','43304   ','43325   ',&
       &'43327   ','43328   ','43329   ','43351   ','43352   ','43451   ','43500   ','43554   ',&
       &'43605   ','43606   ','43651   ','43803   ','43811   ','43872   ','43883   ','43905   ',&
       &'43911   ','43915   ','43916   ','43991   ','43995   ','CCOCCO00','CCOCCO11','CCOCCO12',&
       &'CCOCCO13','CCOCCO14','CCOCFW00','CCOCFW11','CCOCFW12','CCOCFW13','CCOCFW14','CCOCFW15',&
       &'CCOCFW16','CCOCFW17','CCOCFW18','CD000000','CD0CCI00','CD0CCI11','CD0CPJ00','CD0CPJ11',&
       &'CD0HAR00','CD0HAR11','CD0HBC00','CD0HBC11','CD0HBC12','CD0HGC00','CD0HGC11','CD0HGC12',&
       &'CD0HGC13','CD0HGC14','CD0HGC15','CD0HGC16','CD0HGC17','CD0HMA00','CD0HMA11','CD0HMA12',&
       &'CD0HMA13','CD0HOB00','CD0HOB11','CD0HOB12','CD0HOB13','CD0HOL00','CD0HOL11','CD0HOL12',&
       &'CD0HOL13','CD0HOO00','CD0HOO11','CD0HOO12','CD0HT000','CD0HT011','CD0HT012','CD0SM000',&
       &'CD0SM011','CD0SOH00','CD0SOH12','CD0SOH13','CPJ00000','CPJCCI00','CPJCCI11','CPJCCI12',&
       &'CPJCCI13','CPJCCI14','CPJCFW11','CPJCFW12','CPJGFI00','CPJGFI11','CPJGFI12','CPJSOD11',&
       &'CPL00000','CPLSOH00','CPLSOH11','CPLSOH12','CPLST000','CPLST011','CPS00000','CPSCPL00',&
       &'CPSCPL11','CPSCPL12','CPSCPW00','CPSCPW11','CPSHGC00','CPSHGC11','CPW00000','CPWCD000',&
       &'CPWCD011','CPWCFW00','CPWCFW11','CPWCPL00','CPWCPL11','CPWCPS00','CPWCPS11','HT000000',&
       &'HT0CCI00','HT0CCI11','HT0CCO00','HT0CCO11','HT0CCO12','HT0CCO13','HT0CCO14','HT0CCO15',&
       &'HT0CCO16','HT0CCO17','HT0CCO18','HT0CCO19','HT0HBC00','HT0HBC11','HT0HBC12','HT0HGC00',&
       &'HT0HGC11','HT0HGC12','HT0HGC13','HT0HGC14','HT0HGC15','HT0HGC16','HT0HM000','HT0HM011',&
       &'HT0HM012','HT0HM013','HT0HOB00','HT0HOB11','HT0HOL00','HT0HOL11','HT0HOL12','HT0HOL13',&
       &'HT0HOL14','HT0HOL15','HT0HOL16','HT0SD000','HT0SD011','HT0SD012','HT0SEH12','HT0SEH13',&
       &'HT0SM000','HT0SM011','HT0SOH00','HT0SOH11','HT0SSG12','HT0SSG13','HT0SEH00','HT0SEH11',&
       &'HT0SSG00','HT0SSG11','CC0311  ','CPJGBW11','CPJGNG11','CPJSAM11','CPJSAM12','CPJSBB11',&
       &'CPJSBB12','CPJSBB13','CPJSBB14','CPJSBB15','CPJSBB16','CPJSBB17','CPJSBB18','CPJSBB19',&
       &'CPJSBB20','CPJSBB21','CPJSBB23','CPJSMC11','CPJSMC12','CPJSMC13','CPJSOH11','CPJSSB11',&
       &'CPJSSS12','CPJSSY11','CPOSMP11','CPOSSY11','CPPSAM11','CPPSAM12','CPPSAM13','CPPSAM14',&
       &'CPPSAM15','CPPSAM16','CPPSBB11','CPPSBB12','CPPSBB13','CPPSBB14','CPPSBB15','CPPSBB16',&
       &'CPPSBB17','CPPSBB18','CPPSBB19','CPPSBB20','CPPSBB21','CPPSBB22','CPPSSB11','DC0811  ',&
       &'DC0812  ','DC0813  ','DC0911  ','DH0711  ','PC0611  ','QS0111  ','WC0911  ','WC0912  ',&
       &'WC0913  ','WC0914  ','WC0915  ','WC0916  ','WC0917  ','CC0411  ','DC1011  ','DC1012  ',&
       &'DC1013  ','DC1014  ','DC1015  ','DC1016  ','DC1017  ','DC1018  ','DC1019  ','DS0911  ',&
       &'PG0611  ','PG0612  ','PG0613  ','PG0614  ','PS0911  ','WC1011  ','WC1012  ','WC1013  ',&
       &'CX000000','CX0D0000','CX0FBB11','CX0FFS11','CX0FRE11','CX0FTP11','CX0FWS11','CX0GCR11',&
       &'CX0HAW11','CX0HDP00','CX0HDP13','CX0HDP14','CX0HMB12','CX0HOL00','CX0HOL15','CX0HOL16',&
       &'CX0HOL17','CX0HT000','CX0HT012','CX0HT013','CX0HT011','CX0HT014','CX0M0000','CX0R0000',&
       &'CX0SAM12','CX0SE000','CX0SE011','CX0SE012','CX0SE013','CX0SE014','CX0SHN12','CX0SLS11',&
       &'CX0SMA11','CX0SMA12','CX0SMM00','CX0SMM11','CX0SMM12','CX0SSS13','CX0W0000','CX0SDA11',&
       &'RS0511  ','WC0413  ','JC0111  ','JC0112  ','MC0211  ','PS0811  ','PS0812  ','PS0813  ',&
       &'QC0211  ','QC0212  ','RC0011  ','RC0331  ','RC0421  ','RC0511  ','RC0512  ','RC0513  ',&
       &'RC0611  ','RC0612  ','RC0613  ','RF0411  ','RF0412  ','RS0114  ','WC0711  ','WC0712  ',&
       &'CD0SOH11','CN00000 ','CN00011 ','CNF0111 ','CNF0211 ','CNF0311 ','CNHB011 ','CNHT011 ',&
       &'CPPSSS11','HOD00000','HODGA000','HODGA011','HODGA012','HODGA013','HODGA014','HODGA015',&
       &'HODGA016','HODGA017','HODGA018','HODGA019','HODGA020','HODGA021','HODGA022','HODHOI00',&
       &'HODHOI11','SA000000','SA0SB000','SA0SBS00','SA0SCC00','SA0SCH00','SA0SCT00','SA0SCW00',&
       &'SA0SMB00','SA0SME00','SB0SSW00','SBM00000','SCH00000','SMB00000','SME00000','SOC00000',&
       &'SOI00000','SOISCL00','SOISOC00','SOISOS00','SOS00000','SOSSA000','SOSSBM00','SOSSCH00',&
       &'SOSSCL00','SR000000','SR0SA000','SSC00000','SSCSB000','SSCSSB00']

  ! Region 4 habitat types, for TT and UT.
  character(len=8), parameter :: R4HABT(363) = [&
       &'050     ','060     ','070     ','080     ','090     ','100     ','120     ','130     ',&
       &'140     ','150     ','160     ','161     ','162     ','170     ','190     ','195     ',&
       &'41045   ','41115   ','41141   ','41143   ','41144   ','41376   ','41406   ','41416   ',&
       &'41708   ','41709   ','41715   ','41716   ','41717   ','41725   ','41726   ','41813   ',&
       &'41814   ','41815   ','41862   ','41864   ','41915   ','41956   ','41957   ','41970   ',&
       &'41107   ','41108   ','41109   ','41111   ','41112   ','41113   ','41114   ','41365   ',&
       &'41366   ','41367   ','41382   ','41408   ','41409   ','41746   ','41747   ','41816   ',&
       &'41866   ','41867   ','41868   ','41869   ','41871   ','41872   ','41873   ','42001   ',&
       &'42002   ','42003   ','42004   ','42005   ','42006   ','42007   ','42008   ','42009   ',&
       &'42010   ','42011   ','42012   ','42040   ','42041   ','42042   ','42043   ','42044   ',&
       &'42045   ','42046   ','42047   ','42048   ','42049   ','42050   ','42051   ','42052   ',&
       &'42053   ','42054   ','42055   ','42056   ','42080   ','42081   ','42082   ','42083   ',&
       &'42084   ','42085   ','42086   ','42087   ','42088   ','42089   ','42101   ','42102   ',&
       &'42103   ','42104   ','42105   ','42106   ','42107   ','42108   ','42109   ','42110   ',&
       &'42111   ','42201   ','42202   ','42203   ','42204   ','42301   ','42302   ','42303   ',&
       &'42304   ','42401   ','42402   ','42403   ','42500   ','42600   ','42700   ','43002   ',&
       &'43004   ','43006   ','43012   ','43105   ','43202   ','43208   ','43225   ','43227   ',&
       &'43241   ','43271   ','43283   ','43303   ','43305   ','43307   ','43321   ','43354   ',&
       &'43400   ','43552   ','43602   ','43813   ','43881   ','43941   ','43003   ','43005   ',&
       &'43007   ','43008   ','43009   ','43011   ','43013   ','43041   ','43042   ','43044   ',&
       &'43045   ','43081   ','43082   ','43102   ','43201   ','43209   ','43210   ','43221   ',&
       &'43226   ','43244   ','43245   ','43281   ','43286   ','43322   ','43323   ','43324   ',&
       &'43326   ','43601   ','43603   ','43802   ','43804   ','43806   ','43810   ','43851   ',&
       &'43861   ','43901   ','43925   ','46001   ','46002   ','46003   ','46011   ','46021   ',&
       &'46031   ','46041   ','46042   ','46043   ','46051   ','46061   ','46101   ','46111   ',&
       &'46112   ','46113   ','46114   ','46131   ','46132   ','46133   ','46151   ','46152   ',&
       &'46153   ','46154   ','46155   ','46156   ','46157   ','46158   ','46159   ','46171   ',&
       &'46172   ','46173   ','46174   ','46191   ','46192   ','46201   ','46301   ','47001   ',&
       &'47011   ','47012   ','47021   ','47025   ','47002   ','47003   ','47004   ','43001   ',&
       &'43010   ','43043   ','43046   ','43101   ','43103   ','43104   ','43151   ','43152   ',&
       &'43155   ','43203   ','43204   ','43205   ','43206   ','43207   ','43222   ','43223   ',&
       &'43224   ','43228   ','43242   ','43243   ','43301   ','43302   ','43306   ','43308   ',&
       &'43353   ','43551   ','43553   ','43604   ','43801   ','43805   ','43807   ','43808   ',&
       &'43809   ','43812   ','43821   ','43822   ','43831   ','43871   ','43882   ','43921   ',&
       &'43931   ','41050   ','41060   ','41070   ','41080   ','41140   ','41160   ','41195   ',&
       &'41220   ','41221   ','41260   ','41265   ','41266   ','41280   ','41310   ','41313   ',&
       &'41320   ','41323   ','41340   ','41341   ','41343   ','41360   ','41370   ','41371   ',&
       &'41372   ','41375   ','41380   ','41385   ','41390   ','41395   ','41396   ','41397   ',&
       &'41398   ','41399   ','41407   ','41410   ','41415   ','41440   ','41485   ','41490   ',&
       &'41493   ','41497   ','41601   ','41603   ','41635   ','41636   ','41640   ','41645   ',&
       &'41650   ','41651   ','41654   ','41655   ','41660   ','41661   ','41663   ','41670   ',&
       &'41671   ','41690   ','41691   ','41692   ','41702   ','41703   ','41705   ','41706   ',&
       &'41707   ','41714   ','41720   ','41721   ','41723   ','41730   ','41731   ','41732   ',&
       &'41734   ','41745   ','41750   ','41760   ','41780   ','41790   ','41791   ','41795   ',&
       &'41810   ','41811   ','41830   ','41831   ','41861   ','41863   ','41865   ','41920   ',&
       &'41940   ','41955   ','41960   ']

contains

  subroutine HABTYP_FAMILY (KARD2,ARRAY2)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DBCHK_MOD, only: DBCHK
    use PLOT_MOD, only: CPVREF, KODFOR, KODTYP
    use CONTRL_MOD, only: ICYC, JOSTND
    implicit none

    !     TRANSLATES HABITAT TYPE OR PLANT ASSOCIATION CODE INTO A SUBSCRIPT,
    !     ITYPE, AND IF KODTYP IS ZERO, THE ROUTINE RETURNS THE DEFAULT CODE.

    character(len=10) :: KARD2
    real    :: ARRAY2
    logical :: DEBUG

    call DBCHK (DEBUG,'HABTYP',6,ICYC)
    if (DEBUG) write(JOSTND,*)&
         &'ENTERING HABTYP CYCLE,KODTYP,KODFOR,KARD2,ARRAY2,CPVREF= ',&
         &ICYC,KODTYP,KODFOR,KARD2,ARRAY2,CPVREF

    select case (CFG_VARIANTCD)
    case ('BM')
       call PLANT_ASSOCIATION(size(PCOML_BM),PCOML_BM,79,KARD2,ARRAY2,DEBUG)
    case ('EC')
       call PLANT_ASSOCIATION(size(PCOML_EC),PCOML_EC,114,KARD2,ARRAY2,DEBUG)
    case ('LS')
       call PLANT_ASSOCIATION(size(PCOML_LS),PCOML_LS,1,KARD2,ARRAY2,DEBUG)
    case ('OP','PN')
       call PLANT_ASSOCIATION(size(PCOML_PN),PCOML_PN,40,KARD2,ARRAY2,DEBUG)
    case ('WC')
       call PLANT_ASSOCIATION(size(PCOML_WC),PCOML_WC,52,KARD2,ARRAY2,DEBUG)
    case ('CA','NC','OC')
       call TWO_REGIONS(size(PCOML_CA),PCOML_CA,46,KARD2,ARRAY2,DEBUG)
    case ('SO')
       call TWO_REGIONS(size(PCOML_SO),PCOML_SO,49,KARD2,ARRAY2,DEBUG)
    case ('TT','UT')
       call HABITAT_TYPE(size(R4HABT),R4HABT,KARD2,ARRAY2,DEBUG)
    case ('WS')
       call HABITAT_TYPE(size(R5HABT),R5HABT,KARD2,ARRAY2,DEBUG)
    end select
  end subroutine HABTYP_FAMILY

  ! REPORT A PV CODE/PV REFERENCE CODE COMBINATION THAT COULD NOT BE TRANSLATED.

  subroutine CHECK_PV(KARD2,LPVCOD,LPVREF,LPVXXX)
    use ERRGRO_MOD, only: ERRGRO
    implicit none

    character(len=10) :: KARD2
    logical :: LPVCOD,LPVREF,LPVXXX

    if (LPVCOD.and.LPVREF) then
       if (KARD2.ne.' ') return
       call ERRGRO(.true.,34)
    else
       if (.not.LPVCOD) call ERRGRO(.true.,33)
       if (.not.LPVREF) call ERRGRO(.true.,32)
    end if
    LPVXXX = .true.
  end subroutine CHECK_PV

  subroutine PLANT_ASSOCIATION(NPA,PCOML,IDEFLT,KARD2,ARRAY2,DEBUG)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use ERRGRO_MOD, only: ERRGRO
    use PVREF6_MOD, only: PVREF6
    use PVREF9_MOD, only: PVREF9
    use HBDECD_MOD, only: HBDECD
    use VARCOM_MOD, only: PCOM
    use PLOT_MOD, only: CPVREF, ITYPE, KODTYP
    use CONTRL_MOD, only: LSTART, ICL5, JOSTND
    implicit none

    integer :: NPA,IDEFLT
    character(len=8) :: PCOML(NPA)
    character(len=10) :: KARD2
    real    :: ARRAY2
    logical :: DEBUG,LPVCOD,LPVREF,LPVXXX

    !  IF REFERENCE CODE IS NON-ZERO THEN MAP PV CODE/REF. CODE TO
    !  FVS HABITAT TYPE/ECOCLASS CODE. THEN PROCESS FVS CODE

    LPVREF = .false.
    LPVCOD = .false.
    LPVXXX = .false.
    if (CPVREF.ne.' ') then
       if (CFG_VARIANTCD.eq.'LS') then
          call PVREF9(KARD2,ARRAY2,LPVCOD,LPVREF)
       else
          call PVREF6(KARD2,ARRAY2,LPVCOD,LPVREF)
       end if
       ICL5 = 0
       if (DEBUG)write(JOSTND,*)'AFTER PVREF KARD2,ARRAY2= ',&
            &KARD2,ARRAY2
       call CHECK_PV(KARD2,LPVCOD,LPVREF,LPVXXX)
    end if

    if (.not.LPVXXX) then

       !  DECODE PLANT ASSOCIATION OR, IN LS, NATIVE PLANT COMMUNITY CODE. HBDECD
       !  ALSO ACCEPTS A SEQUENCE NUMBER.

       call HBDECD (KODTYP,PCOML,NPA,ARRAY2,KARD2)
       if (DEBUG)write(JOSTND,*)'AFTER HAB DECODE,KODTYP= ',KODTYP
       if (KODTYP .le.0) call ERRGRO(.true.,14)
    end if

    !  DEFAULT CONDITIONS

    if (LPVXXX .or. KODTYP.le.0) KODTYP = IDEFLT

    if (LSTART)write(JOSTND,31) PCOML(KODTYP)
    31 format(/,T12,'PLANT ASSOCIATION CODE USED IN THIS',&
         &' PROJECTION IS ',A8)
    ITYPE = KODTYP
    ICL5 = KODTYP
    PCOM = PCOML(KODTYP)
    KARD2 = PCOM
    if (DEBUG)write(JOSTND,*)'LEAVING HABTYP KODTYP,ITYPE,ICL5,KARD2',&
         &' PCOM =',KODTYP,ITYPE,ICL5,KARD2,PCOM
  end subroutine PLANT_ASSOCIATION

  subroutine TWO_REGIONS(NPA,PCOML,IDEFLT,KARD2,ARRAY2,DEBUG)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use CRDECD_MOD, only: CRDECD
    use PVREF5_MOD, only: PVREF5
    use ERRGRO_MOD, only: ERRGRO
    use PVREF6_MOD, only: PVREF6
    use HBDECD_MOD, only: HBDECD, HABITAT_NUMBER
    use VARCOM_MOD, only: PCOM, PCOMX
    use PLOT_MOD, only: CPVREF, ITYPE, KODFOR, KODTYP
    use CONTRL_MOD, only: LSTART, ICL5, JOSTND
    implicit none

    ! KODTYP NUMBERS THE REGION 6 CODES AFTER THE REGION 5 CODES. ITYPE IS THE
    ! POSITION IN THE REGION'S OWN LIST.

    integer, parameter :: NR5 = size(R5HABT)
    integer :: NPA,IDEFLT,I,LIMIT,IHB
    character(len=8) :: PCOML(NPA)
    character(len=10) :: KARD2
    real    :: ARRAY2
    logical :: DEBUG,LR5,LR6,LPVCOD,LPVREF,LPVXXX,LAGAIN

    LPVREF = .false.
    LPVCOD = .false.
    LPVXXX = .false.

    !  DETERMINE REGION

    select case (CFG_VARIANTCD)
    case ('NC')
       LR5 = KODFOR.gt.0.and. (KODFOR.lt.600.or. KODFOR.eq.705.or. KODFOR.eq.800)
       LR6 = KODFOR.eq.611.or. KODFOR.eq.712
    case ('SO')
       LR5 = any(KODFOR.eq.[505,506,509,511,701,514])
       LR6 = any(KODFOR.eq.[601,602,620,799])
    case default
       LR5 = KODFOR.gt.0.and. KODFOR.lt.600
       LR6 = KODFOR.ge.600
    end select

    !  IF REFERENCE CODE IS NON-ZERO THEN MAP PV CODE/REF. CODE TO
    !  FVS HABITAT TYPE/ECOCLASS CODE. THEN PROCESS FVS CODE

    if (CPVREF.ne.' ') then
       if (LR5) then
          call PVREF5(KARD2,ARRAY2,LPVCOD,LPVREF)
          ICL5 = 0
       else if (LR6) then
          call PVREF6(KARD2,ARRAY2,LPVCOD,LPVREF)
          ICL5 = 0
       end if

       !  PCOMX MARKS THE SECOND PASS AFTER AN UNKNOWN CODE WAS REPORTED.

       LAGAIN = PCOMX.eq.'2NDPASS '
       if (.not.LAGAIN .and. KODTYP.le.0) call CHECK_PV(KARD2,LPVCOD,LPVREF,LPVXXX)
       if (LPVXXX) go to 300
    end if

    !  DIGEST HABITAT TYPE CODE (REGION 5) OR PLANT COMMUNITY CODE (REGION 6)

    if (DEBUG)write(JOSTND,*)'DIGESTING HABITAT CODE: KODFOR,KODTYP= '&
         &,KODFOR,KODTYP
    if (LR5) then
       call CRDECD(KODTYP,R5HABT,NR5,ARRAY2,KARD2)
       if (DEBUG)write(JOSTND,*)'AFTER R5 DECODE,KODTYP= ',KODTYP
       if (KODTYP .lt.0) KODTYP = 0
       ITYPE = KODTYP
    else if (LR6) then
       call HBDECD(KODTYP,PCOML,NPA,ARRAY2,KARD2)
       if (DEBUG)write(JOSTND,*)'AFTER R6 DECODE,KODTYP= ',KODTYP
       if (KODTYP .lt.0) KODTYP = 0
       ITYPE = KODTYP
       if (KODTYP .gt.0)KODTYP = KODTYP+NR5
    end if

    !  FOREST CODE IS ZERO OR THE CODE WAS NOT FOUND. SEARCH BOTH LISTS.

    if (KODFOR.eq.0.or. KODTYP.eq.0) then
       if (DEBUG)write(JOSTND,*)'DIGESTING WITH NO FOREST CODE OR ',&
            &' KODTYP OF ZERO, KODFOR,KODTYP,KARD2= ',KODFOR,KODTYP,KARD2
       LIMIT = NR5 + NPA
       do I = 1,LIMIT
          if (I.le.NR5.and. (KODFOR.eq.0.or. LR5)) then
             if (KARD2(1:8) .eq. R5HABT(I)) then
                KODTYP = I
                ITYPE = I
                go to 300
             end if
          else if (I.gt.NR5) then
             if (KARD2(1:8) .eq. PCOML(I-NR5)) then
                KODTYP = I
                ITYPE = I-NR5
                go to 300
             end if
          end if
       end do

       !  NO MATCH WAS FOUND, TREAT IT AS A SEQUENCE NUMBER.

       if (DEBUG)write(JOSTND,*)'EXAMINING FOR INDEX, ARRAY2= ',ARRAY2
       IHB = HABITAT_NUMBER(ARRAY2)
       if (IHB.gt.0.and. IHB.le.NR5.and. LR5) then
          KODTYP = IHB
          ITYPE = IHB
       else if ((IHB.gt.NR5.and. IHB.le.LIMIT) .and. LR6) then
          KODTYP = IHB
          ITYPE = IHB-NR5
       else
          KODTYP = 0
       end if
    end if

    !  FINAL SETTING AND PRINTING.

    300 continue
    if (KODTYP .ne.0) then
       ICL5 = KODTYP
       if (LR5) then
          KARD2(1:8) = R5HABT(ITYPE)
          PCOM = KARD2(1:8)
          if (LSTART)write(JOSTND,311) KARD2(1:8)
          311 format(/,T12,'HABITAT TYPE CODE USED IN THIS PROJECTION IS ',&
               &A8)
       else if (LR6) then
          KARD2(1:8) = PCOML(ITYPE)
          PCOM = KARD2(1:8)
          if (LSTART)write(JOSTND,312) KARD2(1:8)
          312 format(/,T12,'PLANT COMMUNITY CODE USED IN THIS PROJECTION ',&
               &'IS ',A8)
       end if
    else

       !  DEFAULT CONDITIONS

       if (LSTART.and.(.not.LPVXXX).and.(PCOMX.ne.'2NDPASS '))&
            &call ERRGRO (.true.,14)
       if (KODFOR.eq.0.or. LR5) then
          ITYPE = 0
          KARD2 = 'UNKNOWN   '
          PCOM = 'UNKNOWN '
          PCOMX = '2NDPASS '
          ICL5 = 0
       else
          KODTYP = NR5+IDEFLT
          ITYPE = IDEFLT
          ICL5 = KODTYP
          PCOM = PCOML(ITYPE)
       end if
       if (LSTART)write(JOSTND,312) PCOM
    end if
    if (DEBUG)write(JOSTND,*)'LEAVING HABTYP KODTYP,ITYPE,ICL5,',&
         &'KARD2,PCOM= ',KODTYP,ITYPE,ICL5,KARD2,PCOM
  end subroutine TWO_REGIONS

  subroutine HABITAT_TYPE(NHAB,HABT,KARD2,ARRAY2,DEBUG)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use PVREF4_MOD, only: PVREF4
    use PVREF5_MOD, only: PVREF5
    use CRDECD_MOD, only: CRDECD
    use HBDECD_MOD, only: HABITAT_NUMBER
    use ERRGRO_MOD, only: ERRGRO
    use VARCOM_MOD, only: PCOM, PCOMX
    use PLOT_MOD, only: CPVREF, ITYPE, KODFOR, KODTYP
    use CONTRL_MOD, only: LSTART, ICL5, JOSTND
    implicit none

    integer :: NHAB,I,I2,I1,IHB
    character(len=8) :: HABT(NHAB)
    character(len=10) :: KARD2
    real    :: ARRAY2
    logical :: DEBUG,LPVCOD,LPVREF,LPVXXX

    LPVREF = .false.
    LPVCOD = .false.
    LPVXXX = .false.

    I1 = 0
    I2 = 0
    do I = 1,10
       if (KARD2(I:I).ne.' ') then
          if (I1.eq.0) I1 = I
       else
          if (I1.gt.0.and. I2.eq.0) I2 = I-1
       end if
       20 continue
    end do
    if (I2.eq.0.and. I1.gt.0) I2 = 10
    if (I2-I1.gt.0) then

       !  IF REFERENCE CODE IS NON-ZERO THEN MAP PV CODE/REF. CODE TO
       !  FVS HABITAT TYPE/ECOCLASS CODE. THEN PROCESS FVS CODE

       if (CPVREF.ne.' ') then
          if (CFG_VARIANTCD.eq.'WS') then
             call PVREF5(KARD2,ARRAY2,LPVCOD,LPVREF)
          else
             call PVREF4(KARD2,ARRAY2,LPVCOD,LPVREF)
          end if
          ICL5 = 0
          if (KARD2.ne.'UNKNOWN   ') call CHECK_PV(KARD2,LPVCOD,LPVREF,LPVXXX)
          if (LPVXXX) PCOMX = '2NDPASS '
       end if

       !  DIGEST HABITAT TYPE CODE

       if (DEBUG)write(JOSTND,*)'DIGESTING HABITAT CODE: KODFOR,',&
            &'KODTYP= ',KODFOR,KODTYP
       call CRDECD(KODTYP,HABT,NHAB,ARRAY2,KARD2)
       if (DEBUG)write(JOSTND,*)'AFTER DECODE,KODTYP= ',KODTYP
       if (KODTYP .lt.0) KODTYP = 0
       ITYPE = KODTYP
    else
       KODTYP = 0
       ITYPE = 0
    end if

    !  NO MATCH WAS FOUND, TREAT IT AS A SEQUENCE NUMBER.

    if (KODTYP .eq.0) then
       if (DEBUG)write(JOSTND,*)'EXAMINING FOR INDEX, ARRAY2= ',ARRAY2
       IHB = HABITAT_NUMBER(ARRAY2)
       if (IHB.gt.0.and. IHB.le.NHAB) then
          KODTYP = IHB
          ITYPE = IHB
       end if
    end if

    !  FINAL SETTING AND PRINTING.

    if (KODTYP .ne.0) then
       ICL5 = KODTYP
       KARD2 = HABT(ITYPE)
       if (LSTART)write(JOSTND,311) KARD2
       311 format(/,T12,'HABITAT TYPE CODE USED IN THIS PROJECTION IS ',&
            &A8)
    else
       if ((LSTART).and.(.not.LPVXXX).and.(PCOMX.ne.'2NDPASS '))&
            &call ERRGRO (.true.,14)
       KARD2 = 'UNKNOWN   '
       PCOM = 'UNKNOWN '
       PCOMX = '2NDPASS '
       ICL5 = 0
    end if
    if (DEBUG)write(JOSTND,*)'LEAVING HABTYP KODTYP,ITYPE,ICL5,KARD2='&
         &,KODTYP,ITYPE,ICL5,KARD2
  end subroutine HABITAT_TYPE

end module HABTYP_FAMILY_MOD
