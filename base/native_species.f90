!==================================================!
!   Native FVS, FIA and PLANTS species code tables
!==================================================!
!   Both BLKDAT and the crosswalk read these compile-time tables. Keep
!   blank slots, repeated codes and index order as defined by each model.
module NATIVE_SPECIES_MOD
  use NATIVE_EXTENTS_MOD
  implicit none
  private

  type, public :: SPECIES_CATALOG
    character(len=4), allocatable :: ALPHA(:), FIA(:)
    character(len=6), allocatable :: PLANTS(:)
  end type SPECIES_CATALOG
  public :: GET_SPECIES_CATALOG

  ! AK native index order.
  character(len=4), parameter, public :: ALPHA_AK(MAXSP_AK) = [character(len=4) :: &
       & 'SF ', 'AF ', 'YC ', 'TA ', 'WS ', 'LS ', 'BE ', 'SS ', &
       & 'LP ', 'RC ', 'WH ', 'MH ', 'OS ', 'AD ', 'RA ', 'PB ', &
       & 'AB ', 'BA ', 'AS ', 'CW ', 'WI ', 'SU ', 'OH ']
  character(len=4), parameter, public :: FIA_AK(MAXSP_AK) = [character(len=4) :: &
       & '011', '019', '042', '071', '094', '   ', '095', '098', &
       & '108', '242', '263', '264', '299', '350', '351', '375', &
       & '376', '741', '746', '747', '920', '928', '998']
  character(len=6), parameter, public :: PLANTS_AK(MAXSP_AK) = [character(len=6) :: &
       & 'ABAM  ', 'ABLA  ', 'CANO9 ', 'LALA  ', 'PIGL  ', 'PILU  ', &
       & 'PIMA  ', 'PISI  ', 'PICO  ', 'THPL  ', 'TSHE  ', 'TSME  ', &
       & '2TN   ', 'ALNUS ', 'ALRU2 ', 'BEPA  ', 'BENE4 ', 'POBA2 ', &
       & 'POTR5 ', 'POBAT ', 'SALIX ', 'SASC  ', '2TB   ']

  ! BC native index order.
  character(len=4), parameter, public :: ALPHA_BC(MAXSP_BC) = [character(len=4) :: &
       &'PW ','LW ','FD ','BG ','HW ','CW ','PL ','SE ',&
       &'BL ','PY ','EP ','AT ','AC ','OC ','OH ']
  character(len=4), parameter, public :: FIA_BC(MAXSP_BC) = [character(len=4) :: &
       &'119',   '073',   '202',   '017',   '263',   '242',   '108',&
       &'093',   '019',   '122',   '375',   '746',   '747',   '202',&
       &'376']
  character(len=6), parameter, public :: PLANTS_BC(MAXSP_BC) = [character(len=6) :: &
       &'PIMO3 ','LAOC  ','PSME  ','ABGR  ','TSHE  ','THPL  ','PICO  ',&
       &'PIEN  ','ABLA  ','PIPO  ','BEPA  ','POTR5 ','POBAT ','SOFT  ',&
       &'HARD  ']

  ! BM native index order.
  character(len=4), parameter, public :: ALPHA_BM(MAXSP_BM) = [character(len=4) :: &
       &'WP ',   'WL ',   'DF ',   'GF ',   'MH ',   'WJ ',   'LP ',&
       &'ES ',   'AF ',   'PP ',   'WB ',   'LM ',   'PY ',   'YC ',&
       &'AS ',   'CW ',   'OS ',   'OH ']
  character(len=4), parameter, public :: FIA_BM(MAXSP_BM) = [character(len=4) :: &
       &'119',   '073',   '202',   '017',   '264',   '064',   '108',&
       &'093',   '019',   '122',   '101',   '113',   '231',   '042',&
       &'746',   '747',   '299',   '998']
  character(len=6), parameter, public :: PLANTS_BM(MAXSP_BM) = [character(len=6) :: &
       &'PIMO3 ','LAOC  ','PSME  ','ABGR  ','TSME  ','JUOC  ','PICO  ',&
       &'PIEN  ','ABLA  ','PIPO  ','PIAL  ','PIFL2 ','TABR2 ','CANO9 ',&
       &'POTR5 ','POBAT ','2TN   ','2TB   ']

  ! CA native index order.
  character(len=4), parameter, public :: ALPHA_CA(MAXSP_CA) = [character(len=4) :: &
       &'PC ',   'IC ',   'RC ',   'WF ',   'RF ',   'SH ',   'DF ',&
       &'WH ',   'MH ',   'WB ',   'KP ',   'LP ',   'CP ',   'LM ',&
       &'JP ',   'SP ',   'WP ',   'PP ',   'MP ',   'GP ',   'WJ ',&
       &'BR ',   'GS ',   'PY ',   'OS ',   'LO ',   'CY ',   'BL ',&
       &'EO ',   'WO ',   'BO ',   'VO ',   'IO ',   'BM ',   'BU ',&
       &'RA ',   'MA ',   'GC ',   'DG ',   'FL ',   'WN ',   'TO ',&
       &'SY ',   'AS ',   'CW ',   'WI ',   'CN ',   'CL ',   'OH ',&
       &'RW ']
  character(len=4), parameter, public :: FIA_CA(MAXSP_CA) = [character(len=4) :: &
       &'041',   '081',   '242',   '015',   '020',   '021',   '202',&
       &'263',   '264',   '101',   '103',   '108',   '109',   '113',&
       &'116',   '117',   '119',   '122',   '124',   '127',   '064',&
       &'092',   '212',   '231',   '299',   '801',   '805',   '807',&
       &'811',   '815',   '818',   '821',   '839',   '312',   '333',&
       &'351',   '361',   '431',   '492',   '542',   '600',   '631',&
       &'730',   '746',   '747',   '920',   '251',   '981',   '998',&
       &'211']
  character(len=6), parameter, public :: PLANTS_CA(MAXSP_CA) = [character(len=6) :: &
       &'CHLA  ','CADE27','THPL  ','ABCO  ','ABMA  ','ABSH  ','PSME  ',&
       &'TSHE  ','TSME  ','PIAL  ','PIAT  ','PICO  ','PICO3 ','PIFL2 ',&
       &'PIJE  ','PILA  ','PIMO3 ','PIPO  ','PIRA2 ','PISA2 ','JUOC  ',&
       &'PIBR  ','SEGI2 ','TABR2 ','2TN   ','QUAG  ','QUCH2 ','QUDO  ',&
       &'QUEN  ','QUGA4 ','QUKE  ','QULO  ','QUWI2 ','ACMA3 ','AECA  ',&
       &'ALRU2 ','ARME  ','CHCHC4','CONU4 ','FRLA  ','JUGLA ','LIDE3 ',&
       &'PLRA  ','POTR5 ','POBAT ','SALIX ','TOCA  ','UMCA  ','2TB   ',&
       &'SESE3 ']

  ! CI native index order.
  character(len=4), parameter, public :: ALPHA_CI(MAXSP_CI) = [character(len=4) :: &
       &'WP ',   'WL ',   'DF ',   'GF ',   'WH ',&
       &'RC ',   'LP ',   'ES ',   'AF ',   'PP ',&
       &'WB ',   'PY ',   'AS ',   'WJ ',   'MC ',&
       &'LM ',   'CW ',   'OS ',   'OH ']
  character(len=4), parameter, public :: FIA_CI(MAXSP_CI) = [character(len=4) :: &
       &'119',   '073',   '202',   '017',   '263',&
       &'242',   '108',   '093',   '019',   '122',&
       &'101',   '231',   '746',   '064',   '475',&
       &'113',   '747',   '299',   '998']
  character(len=6), parameter, public :: PLANTS_CI(MAXSP_CI) = [character(len=6) :: &
       &'PIMO3 ','LAOC  ','PSME  ','ABGR  ','TSHE  ',&
       &'THPL  ','PICO  ','PIEN  ','ABLA  ','PIPO  ',&
       &'PIAL  ','TABR2 ','POTR5 ','JUOC  ','CELE3 ',&
       &'PIFL2 ','POBAT ','2TN   ','2TB   ']

  ! CR native index order.
  character(len=4), parameter, public :: ALPHA_CR(MAXSP_CR) = [character(len=4) :: &
       &'AF ',   'CB ',   'DF ',   'GF ',   'WF ',   'MH ',   'RC ',&
       &'WL ',   'BC ',   'LM ',   'LP ',   'PI ',   'PP ',   'WB ',&
       &'SW ',   'UJ ',   'BS ',   'ES ',   'WS ',   'AS ',   'NC ',&
       &'PW ',   'GO ',   'AW ',   'EM ',   'BK ',   'SO ',   'PB ',&
       &'AJ ',   'RM ',   'OJ ',   'ER ',   'PM ',   'PD ',   'AZ ',&
       &'CI ',   'OS ',   'OH ']
  character(len=4), parameter, public :: FIA_CR(MAXSP_CR) = [character(len=4) :: &
       &'019',   '018',   '202',   '017',   '015',   '264',   '242',&
       &'073',   '102',   '113',   '108',   '106',   '122',   '101',&
       &'114',   '065',   '096',   '093',   '094',   '746',   '749',&
       &'745',   '814',   '803',   '810',   '823',   '843',   '375',&
       &'063',   '066',   '069',   '068',   '133',   '134',   '143',&
       &'118',   '299',   '998']
  character(len=6), parameter, public :: PLANTS_CR(MAXSP_CR) = [character(len=6) :: &
       &'ABLA  ','ABLAA ','PSME  ','ABGR  ','ABCO  ','TSME  ','THPL  ',&
       &'LAOC  ','PIAR  ','PIFL2 ','PICO  ','PIED  ','PIPO  ','PIAL  ',&
       &'PIST3 ','JUOS  ','PIPU  ','PIEN  ','PIGL  ','POTR5 ','POAN3 ',&
       &'PODEM ','QUGA  ','QUAR  ','QUEM  ','QUMA2 ','QUHY  ','BEPA  ',&
       &'JUDE2 ','JUSC2 ','JUMO  ','JUVI  ','PIMO  ','PIDI3 ','PIMOF ',&
       &'PILE  ','2TN   ','2TB   ']

  ! CS native index order.
  character(len=4), parameter, public :: ALPHA_CS(MAXSP_CS) = [character(len=4) :: &
       &'RC ',   'JU ',   'SP ',   'VP ',   'LP ',   'OS ',   'WP ',&
       &'WN ',   'BN ',   'TL ',   'TS ',   'WT ',   'BG ',   '   ',&
       &'SH ',   'SL ',   'MH ',   'PH ',   'HI ',   'WH ',   'BH ',&
       &'PE ',   'BI ',   'AB ',   'BA ',   'PA ',   'UA ',   'EC ',&
       &'RM ',   'BE ',   'SV ',   'BC ',   'AE ',   'SG ',   'HK ',&
       &'WE ',   'EL ',   'SI ',   'RL ',   'RE ',   'YP ',   'BW ',&
       &'SM ',   'AS ',   'WA ',   'GA ',   'WO ',   'RO ',   'SK ',&
       &'BO ',   'SO ',   'BJ ',   'CK ',   'SW ',   'BR ',   'SN ',&
       &'PO ',   'DO ',   'CO ',   'PN ',   'CB ',   'QI ',   'OV ',&
       &'WK ',   'NK ',   'WL ',   'QS ',   '   ',   'SS ',   'OB ',&
       &'CA ',   'PS ',   'HL ',   'BP ',   'BT ',   'QA ',   'BK ',&
       &'   ',   'SY ',   'BY ',   'RB ',   'SU ',   'WI ',   'BL ',&
       &'OH ',   'AH ',   'RD ',   'DW ',   'HT ',   'KC ',   'OO ',&
       &'CT ',   'MV ',   'MB ',   'HH ',   'SD ']
  character(len=4), parameter, public :: FIA_CS(MAXSP_CS) = [character(len=4) :: &
       &'068',   '057',   '110',   '132',   '131',   '299',   '129',&
       &'602',   '601',   '690',   '694',   '691',   '693',   '   ',&
       &'407',   '405',   '409',   '403',   '400',   '401',   '402',&
       &'404',   '408',   '531',   '543',   '545',   '546',   '742',&
       &'316',   '313',   '317',   '762',   '972',   '461',   '462',&
       &'971',   '970',   '974',   '975',   '977',   '621',   '951',&
       &'318',   '540',   '541',   '544',   '802',   '833',   '812',&
       &'837',   '806',   '824',   '826',   '804',   '823',   '825',&
       &'835',   '836',   '832',   '830',   '813',   '817',   '822',&
       &'827',   '828',   '831',   '834',   '   ',   '931',   '331',&
       &'450',   '521',   '552',   '741',   '743',   '746',   '901',&
       &'   ',   '731',   '221',   '373',   '611',   '920',   '922',&
       &'998',   '391',   '471',   '491',   '500',   '571',   '641',&
       &'651',   '653',   '680',   '701',   '711']
  character(len=6), parameter, public :: PLANTS_CS(MAXSP_CS) = [character(len=6) :: &
       &'JUVI  ','JUNIP ','PIEC2 ','PIVI2 ','PITA  ','2TN   ','PIST  ',&
       &'JUNI  ','JUCI  ','NYSSA ','NYBI  ','NYAQ2 ','NYSY  ','      ',&
       &'CAOV2 ','CALA21','CAAL27','CAGL8 ','CARYA ','CAAQ2 ','CACO15',&
       &'CAIL2 ','CATE9 ','FAGR  ','FRNI  ','FRPR  ','FRQU  ','PODE3 ',&
       &'ACRU  ','ACNE2 ','ACSA2 ','PRSE2 ','ULAM  ','CELA  ','CEOC  ',&
       &'ULAL  ','ULMUS ','ULPU  ','ULRU  ','ULTH  ','LITU  ','TIAM  ',&
       &'ACSA3 ','FRAXI ','FRAM2 ','FRPE  ','QUAL  ','QURU  ','QUFA  ',&
       &'QUVE  ','QUCO2 ','QUMA3 ','QUMU  ','QUBI  ','QUMA2 ','QUMI  ',&
       &'QUST  ','QUSI2 ','QUPR2 ','QUPA2 ','QUPA5 ','QUIM  ','QULY  ',&
       &'QUNI  ','QUNU  ','QUPH  ','QUSH  ','      ','SAAL5 ','AEGL  ',&
       &'CATAL ','DIVI5 ','GLTR  ','POBA2 ','POGR4 ','POTR5 ','ROPS  ',&
       &'      ','PLOC  ','TADI2 ','BENI  ','LIST2 ','SALIX ','SANI  ',&
       &'2TB   ','CACA18','CECA4 ','COFL2 ','CRATA ','GYDI  ','MAPO  ',&
       &'MAAC  ','MAVI2 ','MORUS ','OSVI  ','OXAR  ']

  ! EC native index order.
  character(len=4), parameter, public :: ALPHA_EC(MAXSP_EC) = [character(len=4) :: &
       &'WP ',   'WL ',   'DF ',   'SF ',   'RC ',&
       &'GF ',   'LP ',   'ES ',   'AF ',   'PP ',&
       &'WH ',   'MH ',   'PY ',   'WB ',   'NF ',&
       &'WF ',   'LL ',   'YC ',   'WJ ',   'BM ',&
       &'VN ',   'RA ',   'PB ',   'GC ',   'DG ',&
       &'AS ',   'CW ',   'WO ',   'PL ',   'WI ',&
       &'OS ',   'OH ']
  character(len=4), parameter, public :: FIA_EC(MAXSP_EC) = [character(len=4) :: &
       &'119',   '073',   '202',   '011',   '242',&
       &'017',   '108',   '093',   '019',   '122',&
       &'263',   '264',   '231',   '101',   '022',&
       &'015',   '072',   '042',   '064',   '312',&
       &'324',   '351',   '375',   '431',   '492',&
       &'746',   '747',   '815',   '760',   '920',&
       &'299',   '998']
  character(len=6), parameter, public :: PLANTS_EC(MAXSP_EC) = [character(len=6) :: &
       &'PIMO3 ','LAOC  ','PSME  ','ABAM  ','THPL  ',&
       &'ABGR  ','PICO  ','PIEN  ','ABLA  ','PIPO  ',&
       &'TSHE  ','TSME  ','TABR2 ','PIAL  ','ABPR  ',&
       &'ABCO  ','LALY  ','CANO9 ','JUOC  ','ACMA3 ',&
       &'ACCI  ','ALRU2 ','BEPA  ','CHCHC4','CONU4 ',&
       &'POTR5 ','POBAT ','QUGA4 ','PRUNU ','SALIX ',&
       &'2TN   ','2TB   ']

  ! EM native index order.
  character(len=4), parameter, public :: ALPHA_EM(MAXSP_EM) = [character(len=4) :: &
       &'WB ',   'WL ',   'DF ',   'LM ',   'LL ',   'RM ',   'LP ',&
       &'ES ',   'AF ',   'PP ',   'GA ',   'AS ',   'CW ',   'BA ',&
       &'PW ',   'NC ',   'PB ',   'OS ',   'OH ']
  character(len=4), parameter, public :: FIA_EM(MAXSP_EM) = [character(len=4) :: &
       &'101',   '073',   '202',   '113',   '072',   '066',   '108',&
       &'093',   '019',   '122',   '544',   '746',   '747',   '741',&
       &'745',   '749',   '375',   '299',   '998']
  character(len=6), parameter, public :: PLANTS_EM(MAXSP_EM) = [character(len=6) :: &
       &'PIAL  ','LAOC  ','PSME  ','PIFL2 ','LALY  ','JUSC2 ','PICO  ',&
       &'PIEN  ','ABLA  ','PIPO  ','FRPE  ','POTR5 ','POBAT ','POBA2 ',&
       &'PODEM ','POAN3 ','BEPA  ','2TN   ','2TB   ']

  ! IE native index order.
  character(len=4), parameter, public :: ALPHA_IE(MAXSP_IE) = [character(len=4) :: &
       &'WP ',   'WL ',   'DF ',   'GF ',   'WH ',   'RC ',   'LP ',&
       &'ES ',   'AF ',   'PP ',   'MH ',   'WB ',   'LM ',   'LL ',&
       &'PM ',   'RM ',   'PY ',   'AS ',   'CO ',   'MM ',   'PB ',&
       &'OH ',   'OS ']
  character(len=4), parameter, public :: FIA_IE(MAXSP_IE) = [character(len=4) :: &
       &'119',   '073',   '202',   '017',   '263',   '242',   '108',&
       &'093',   '019',   '122',   '264',   '101',   '113',   '072',&
       &'133',   '066',   '231',   '746',   '740',   '321',   '375',&
       &'998',   '299']
  character(len=6), parameter, public :: PLANTS_IE(MAXSP_IE) = [character(len=6) :: &
       &'PIMO3 ','LAOC  ','PSME  ','ABGR  ','TSHE  ','THPL  ','PICO  ',&
       &'PIEN  ','ABLA  ','PIPO  ','TSME  ','PIAL  ','PIFL2 ','LALY  ',&
       &'PIMO  ','JUSC2 ','TABR2 ','POTR5 ','POPUL ','ACGL  ','BEPA  ',&
       &'2TB   ','2TN   ']

  ! KT native index order.
  character(len=4), parameter, public :: ALPHA_KT(MAXSP_KT) = [character(len=4) :: &
       &'WP ',   'WL ',   'DF ',   'GF ',   'WH ',   'RC ',   'LP ',&
       &'ES ',   'AF ',   'PP ',   'OT ']
  character(len=4), parameter, public :: FIA_KT(MAXSP_KT) = [character(len=4) :: &
       &'119',   '073',   '202',   '017',   '263',   '242',   '108',&
       &'093',   '019',   '122',   '999']
  character(len=6), parameter, public :: PLANTS_KT(MAXSP_KT) = [character(len=6) :: &
       &'PIMO3 ','LAOC  ','PSME  ','ABGR  ','TSHE  ','THPL  ','PICO  ',&
       &'PIEN  ','ABLA  ','PIPO  ','2TREE ']

  ! LS native index order.
  character(len=4), parameter, public :: ALPHA_LS(MAXSP_LS) = [character(len=4) :: &
       &'JP ',   'SC ',   'RN ',   'RP ',   'WP ',   'WS ',   'NS ',&
       &'BF ',   'BS ',   'TA ',   'WC ',   'EH ',   'OS ',   'RC ',&
       &'BA ',   'GA ',   'EC ',   'SV ',   'RM ',   'BC ',   'AE ',&
       &'RL ',   'RE ',   'YB ',   'BW ',   'SM ',   'BM ',   'AB ',&
       &'WA ',   'WO ',   'SW ',   'BR ',   'CK ',   'RO ',   'BO ',&
       &'NP ',   'BH ',   'PH ',   'SH ',   'BT ',   'QA ',   'BP ',&
       &'PB ',   '   ',   'BN ',   'WN ',   'HH ',   'BK ',   'OH ',&
       &'BE ',   'ST ',   'MM ',   'AH ',   'AC ',   'HK ',   'DW ',&
       &'HT ',   'AP ',   'BG ',   'SY ',   'PR ',   'CC ',   'PL ',&
       &'WI ',   'BL ',   'DM ',   'SS ',   'MA ']
  character(len=4), parameter, public :: FIA_LS(MAXSP_LS) = [character(len=4) :: &
       &'105',   '130',   '125',   '125',   '129',   '094',   '091',&
       &'012',   '095',   '071',   '241',   '261',   '299',   '068',&
       &'543',   '544',   '742',   '317',   '316',   '762',   '972',&
       &'975',   '977',   '371',   '951',   '318',   '314',   '531',&
       &'541',   '802',   '804',   '823',   '826',   '833',   '837',&
       &'809',   '402',   '403',   '407',   '743',   '746',   '741',&
       &'375',   '   ',   '601',   '602',   '701',   '901',   '998',&
       &'313',   '315',   '319',   '391',   '421',   '462',   '491',&
       &'500',   '660',   '693',   '731',   '761',   '763',   '760',&
       &'920',   '922',   '923',   '931',   '935']
  character(len=6), parameter, public :: PLANTS_LS(MAXSP_LS) = [character(len=6) :: &
       &'PIBA2 ','PISY  ','PIRE  ','PIRE  ','PIST  ','PIGL  ','PIAB  ',&
       &'ABBA  ','PIMA  ','LALA  ','THOC2 ','TSCA  ','2TN   ','JUVI  ',&
       &'FRNI  ','FRPE  ','PODE3 ','ACSA2 ','ACRU  ','PRSE2 ','ULAM  ',&
       &'ULRU  ','ULTH  ','BEAL2 ','TIAM  ','ACSA3 ','ACNI5 ','FAGR  ',&
       &'FRAM2 ','QUAL  ','QUBI  ','QUMA2 ','QUMU  ','QURU  ','QUVE  ',&
       &'QUEL  ','CACO15','CAGL8 ','CAOV2 ','POGR4 ','POTR5 ','POBA2 ',&
       &'BEPA  ','      ','JUCI  ','JUNI  ','OSVI  ','ROPS  ','2TB   ',&
       &'ACNE2 ','ACPE  ','ACSP2 ','CACA18','CADE12','CEOC  ','COFL2 ',&
       &'CRATA ','MALUS ','NYSY  ','PLOC  ','PRPE2 ','PRVI  ','PRUNU ',&
       &'SALIX ','SANI  ','SAERF ','SAAL5 ','SOAM3 ']

  ! NC native index order.
  character(len=4), parameter, public :: ALPHA_NC(MAXSP_NC) = [character(len=4) :: &
       &'OS ',   'SP ',   'DF ',   'WF ',   'MA ',   'IC ',   'BO ',&
       &'TO ',   'RF ',   'PP ',   'OH ',   'RW ']
  character(len=4), parameter, public :: FIA_NC(MAXSP_NC) = [character(len=4) :: &
       &'299',   '117',   '202',   '015',   '361',   '081',   '818',&
       &'631',   '020',   '122',   '998',   '211']
  character(len=6), parameter, public :: PLANTS_NC(MAXSP_NC) = [character(len=6) :: &
       &'2TN   ','PILA  ','PSME  ','ABCO  ','ARME  ','CADE27','QUKE  ',&
       &'LIDE3 ','ABMA  ','PIPO  ','2TB   ','SESE3 ']

  ! NE native index order.
  character(len=4), parameter, public :: ALPHA_NE(MAXSP_NE) = [character(len=4) :: &
       &'BF ',   'TA ',   'WS ',   'RS ',   'NS ',   'BS ',   'PI ',&
       &'RN ',   'WP ',   'LP ',   'VP ',   'WC ',   'AW ',   'RC ',&
       &'JU ',   'EH ',   'HM ',   'OP ',   'JP ',   'SP ',   'TM ',&
       &'PP ',   'PD ',   'SC ',   'OS ',   'RM ',   'SM ',   'BM ',&
       &'SV ',   'YB ',   'SB ',   'RB ',   'PB ',   'GB ',   'HI ',&
       &'PH ',   'SL ',   'SH ',   'MH ',   'AB ',   'AS ',   'WA ',&
       &'BA ',   'GA ',   'PA ',   'YP ',   'SU ',   'CT ',   'QA ',&
       &'BP ',   'EC ',   'BT ',   'PY ',   'BC ',   'WO ',   'BR ',&
       &'CK ',   'PO ',   'OK ',   'SO ',   'QI ',   'WK ',   'PN ',&
       &'CO ',   'SW ',   'SN ',   'RO ',   'SK ',   'BO ',   'CB ',&
       &'   ',   'BU ',   'YY ',   'WR ',   'HK ',   'PS ',   'HY ',&
       &'BN ',   'WN ',   'OO ',   'MG ',   'MV ',   'AP ',   'WT ',&
       &'BG ',   'SD ',   'PW ',   'SY ',   'WL ',   'BK ',   'BL ',&
       &'SS ',   'BW ',   'WB ',   'EL ',   'AE ',   'RL ',   'OH ',&
       &'BE ',   'ST ',   'AI ',   'SE ',   'AH ',   'DW ',   'HT ',&
       &'HH ',   'PL ',   'PR ']
  character(len=4), parameter, public :: FIA_NE(MAXSP_NE) = [character(len=4) :: &
       &'012',   '071',   '094',   '097',   '091',   '095',   '090',&
       &'125',   '129',   '131',   '132',   '241',   '043',   '068',&
       &'057',   '261',   '260',   '100',   '105',   '110',   '123',&
       &'126',   '128',   '130',   '299',   '316',   '318',   '314',&
       &'317',   '371',   '372',   '373',   '375',   '379',   '400',&
       &'403',   '405',   '407',   '409',   '531',   '540',   '541',&
       &'543',   '544',   '545',   '621',   '611',   '651',   '746',&
       &'741',   '742',   '743',   '744',   '762',   '802',   '823',&
       &'826',   '835',   '800',   '806',   '817',   '827',   '830',&
       &'832',   '804',   '825',   '833',   '812',   '837',   '813',&
       &'   ',   '330',   '332',   '374',   '462',   '521',   '591',&
       &'601',   '602',   '641',   '650',   '653',   '660',   '691',&
       &'693',   '711',   '712',   '731',   '831',   '901',   '922',&
       &'931',   '951',   '952',   '970',   '972',   '975',   '998',&
       &'313',   '315',   '341',   '356',   '391',   '491',   '500',&
       &'701',   '760',   '761']
  character(len=6), parameter, public :: PLANTS_NE(MAXSP_NE) = [character(len=6) :: &
       &'ABBA  ','LALA  ','PIGL  ','PIRU  ','PIAB  ','PIMA  ','PICEA ',&
       &'PIRE  ','PIST  ','PITA  ','PIVI2 ','THOC2 ','CHTH2 ','JUVI  ',&
       &'JUNIP ','TSCA  ','TSUGA ','PINUS ','PIBA2 ','PIEC2 ','PIPU5 ',&
       &'PIRI  ','PISE  ','PISY  ','2TN   ','ACRU  ','ACSA3 ','ACNI5 ',&
       &'ACSA2 ','BEAL2 ','BELE  ','BENI  ','BEPA  ','BEPO  ','CARYA ',&
       &'CAGL8 ','CALA21','CAOV2 ','CAAL27','FAGR  ','FRAXI ','FRAM2 ',&
       &'FRNI  ','FRPE  ','FRPR  ','LITU  ','LIST2 ','MAAC  ','POTR5 ',&
       &'POBA2 ','PODE3 ','POGR4 ','POHE4 ','PRSE2 ','QUAL  ','QUMA2 ',&
       &'QUMU  ','QUST  ','QUERC ','QUCO2 ','QUIM  ','QUNI  ','QUPA2 ',&
       &'QUPR2 ','QUBI  ','QUMI  ','QURU  ','QUFA  ','QUVE  ','QUPA5 ',&
       &'      ','AESCU ','AEFL  ','BEOC2 ','CEOC  ','DIVI5 ','ILOP  ',&
       &'JUCI  ','JUNI  ','MAPO  ','MAGNO ','MAVI2 ','MALUS ','NYAQ2 ',&
       &'NYSY  ','OXAR  ','PATO2 ','PLOC  ','QUPH  ','ROPS  ','SANI  ',&
       &'SAAL5 ','TIAM  ','TIAMH ','ULMUS ','ULAM  ','ULRU  ','2TB   ',&
       &'ACNE2 ','ACPE  ','AIAL  ','AMELA ','CACA18','COFL2 ','CRATA ',&
       &'OSVI  ','PRUNU ','PRPE2 ']

  ! OC native index order.
  character(len=4), parameter, public :: ALPHA_OC(MAXSP_OC) = [character(len=4) :: &
       &'PC ',   'IC ',   'RC ',   'GF ',   'RF ',   'SH ',   'DF ',&
       &'WH ',   'MH ',   'WB ',   'KP ',   'LP ',   'CP ',   'LM ',&
       &'JP ',   'SP ',   'WP ',   'PP ',   'MP ',   'GP ',   'WJ ',&
       &'BR ',   'GS ',   'PY ',   'OS ',   'LO ',   'CY ',   'BL ',&
       &'EO ',   'WO ',   'BO ',   'VO ',   'IO ',   'BM ',   'BU ',&
       &'RA ',   'MA ',   'GC ',   'DG ',   'FL ',   'WN ',   'TO ',&
       &'SY ',   'AS ',   'CW ',   'WI ',   'CN ',   'CL ',   'OH ',&
       &'RW ']
  character(len=4), parameter, public :: FIA_OC(MAXSP_OC) = [character(len=4) :: &
       &'041',   '081',   '242',   '017',   '020',   '021',   '202',&
       &'263',   '264',   '101',   '103',   '108',   '109',   '113',&
       &'116',   '117',   '119',   '122',   '124',   '127',   '064',&
       &'092',   '212',   '231',   '299',   '801',   '805',   '807',&
       &'811',   '815',   '818',   '821',   '839',   '312',   '333',&
       &'351',   '361',   '431',   '492',   '542',   '600',   '631',&
       &'730',   '746',   '747',   '920',   '251',   '981',   '998',&
       &'211']
  character(len=6), parameter, public :: PLANTS_OC(MAXSP_OC) = [character(len=6) :: &
       &'CHLA  ','CADE27','THPL  ','ABGR  ','ABMA  ','ABSH  ','PSME  ',&
       &'TSHE  ','TSME  ','PIAL  ','PIAT  ','PICO  ','PICO3 ','PIFL2 ',&
       &'PIJE  ','PILA  ','PIMO3 ','PIPO  ','PIRA2 ','PISA2 ','JUOC  ',&
       &'PIBR  ','SEGI2 ','TABR2 ','2TN   ','QUAG  ','QUCH2 ','QUDO  ',&
       &'QUEN  ','QUGA4 ','QUKE  ','QULO  ','QUWI2 ','ACMA3 ','AECA  ',&
       &'ALRU2 ','ARME  ','CHCHC4','CONU4 ','FRLA  ','JUGLA ','LIDE3 ',&
       &'PLRA  ','POTR5 ','POBAT ','SALIX ','TOCA  ','UMCA  ','2TB   ',&
       &'SESE3 ']

  ! ON native index order.
  character(len=4), parameter, public :: ALPHA_ON(MAXSP_ON) = [character(len=4) :: &
       &'PJ ','PS ','RN ','RP ','PW ','SW ','SN ','BF ',& ! 8
       &'SB ','TA ','CE ','HE ','SO ','CR ','AB ','AR ','CW ','MV ',& !18
       &'MR ','CB ','EW ','ES ','ER ','BY ','BD ','MH ','MB ','BE ',& !28
       &'AW ','OW ','OP ','OB ','OC ','OR ','BO ','PN ','HB ','HP ',& !38
       &'HU ','PG ','PT ','PB ','BW ','CH ','BT ','WB ','IW ','LB ',& !48
       &'NC ','MM ','MS ','MT ','BB ','CA ','BH ','DF ','HT ','ML ',& !58
       &'GB ','SY ','CP ','CC ','PL ','WI ','WI ','WI ','SS ','AM ',& !68
       &'JP ','WP ','SP ','BP ']
  character(len=4), parameter, public :: FIA_ON(MAXSP_ON) = [character(len=4) :: &
       &'105',   '130',   '125',   '125',   '129',   '094',   '091',&
       &'012',   '095',   '071',   '241',   '261',   '298',   '068',&
       &'543',   '544',   '742',   '317',   '316',   '762',   '972',&
       &'975',   '977',   '371',   '951',   '318',   '314',   '531',&
       &'541',   '802',   '804',   '823',   '826',   '833',   '837',&
       &'809',   '402',   '403',   '407',   '743',   '746',   '741',&
       &'375',   '   ',   '601',   '602',   '701',   '901',   '   ',&
       &'313',   '315',   '319',   '391',   '421',   '462',   '491',&
       &'500',   '660',   '693',   '731',   '761',   '763',   '760',&
       &'920',   '922',   '923',   '931',   '935',   '105',   '129',&
       &'094',   '095']
  character(len=6), parameter, public :: PLANTS_ON(MAXSP_ON) = [character(len=6) :: &
       &'PIBA2 ','PISY  ','PIRE  ','PIRE  ','PIST  ','PIGL  ','PIAB  ',&
       &'ABBA  ','PIMA  ','LALA  ','THOC2 ','TSCA  ','2TE   ','JUVI  ',&
       &'FRNI  ','FRPE  ','PODE3 ','ACSA2 ','ACRU  ','PRSE2 ','ULAM  ',&
       &'ULRU  ','ULTH  ','BEAL2 ','TIAM  ','ACSA3 ','ACNI5 ','FAGR  ',&
       &'FRAM2 ','QUAL  ','QUBI  ','QUMA2 ','QUMU  ','QURU  ','QUVE  ',&
       &'QUEL  ','CACO15','CAGL8 ','CAOV2 ','POGR4 ','POTR5 ','POBA2 ',&
       &'BEPA  ','      ','JUCI  ','JUNI  ','OSVI  ','ROPS  ','      ',&
       &'ACNE2 ','ACPE  ','ACSP2 ','CACA18','CADE12','CEOC  ','COFL2 ',&
       &'CRATA ','MALUS ','NYSY  ','PLOC  ','PRPE2 ','PRVI  ','PRUNU ',&
       &'SALIX ','SANI  ','SAERF ','SAAL5 ','SOAM3 ','PIBA2 ','PIST  ',&
       &'PIGL  ','PIMA  ']

  ! OP native index order.
  character(len=4), parameter, public :: ALPHA_OP(MAXSP_OP) = [character(len=4) :: &
       &'SF ',   'WF ',   'GF ',   'AF ',   'RF ',   'SS ',   'NF ',&
       &'YC ',   'IC ',   'ES ',   'LP ',   'JP ',   'SP ',   'WP ',&
       &'PP ',   'DF ',   'RW ',   'RC ',   'WH ',   'MH ',   'BM ',&
       &'RA ',   'MA ',   'TO ',   'GC ',   'AS ',   'CW ',   'WO ',&
       &'WJ ',   'LL ',   'WB ',   'KP ',   'PY ',   'DG ',   'HT ',&
       &'CH ',   'WI ',   '   ',   'OT ']
  character(len=4), parameter, public :: FIA_OP(MAXSP_OP) = [character(len=4) :: &
       &'011',   '015',   '017',   '019',   '020',   '098',   '022',&
       &'042',   '081',   '093',   '108',   '116',   '117',   '119',&
       &'122',   '202',   '211',   '242',   '263',   '264',   '312',&
       &'351',   '361',   '631',   '431',   '746',   '747',   '815',&
       &'064',   '072',   '101',   '103',   '231',   '492',   '500',&
       &'768',   '920',   '   ',   '999']
  character(len=6), parameter, public :: PLANTS_OP(MAXSP_OP) = [character(len=6) :: &
       &'ABAM  ','ABCO  ','ABGR  ','ABLA  ','ABMA  ','PISI  ','ABPR  ',&
       &'CANO9 ','CADE27','PIEN  ','PICO  ','PIJE  ','PILA  ','PIMO3 ',&
       &'PIPO  ','PSME  ','SESE3 ','THPL  ','TSHE  ','TSME  ','ACMA3 ',&
       &'ALRU2 ','ARME  ','LIDE3 ','CHCHC4','POTR5 ','POBAT ','QUGA4 ',&
       &'JUOC  ','LALY  ','PIAL  ','PIAT  ','TABR2 ','CONU4 ','CRATA ',&
       &'PREM  ','SALIX ','      ','2TREE ']

  ! PN native index order.
  character(len=4), parameter, public :: ALPHA_PN(MAXSP_PN) = [character(len=4) :: &
       &'SF ',   'WF ',   'GF ',   'AF ',   'RF ',   'SS ',   'NF ',&
       &'YC ',   'IC ',   'ES ',   'LP ',   'JP ',   'SP ',   'WP ',&
       &'PP ',   'DF ',   'RW ',   'RC ',   'WH ',   'MH ',   'BM ',&
       &'RA ',   'WA ',   'PB ',   'GC ',   'AS ',   'CW ',   'WO ',&
       &'WJ ',   'LL ',   'WB ',   'KP ',   'PY ',   'DG ',   'HT ',&
       &'CH ',   'WI ',   '   ',   'OT ']
  character(len=4), parameter, public :: FIA_PN(MAXSP_PN) = [character(len=4) :: &
       &'011',   '015',   '017',   '019',   '020',   '098',   '022',&
       &'042',   '081',   '093',   '108',   '116',   '117',   '119',&
       &'122',   '202',   '211',   '242',   '263',   '264',   '312',&
       &'351',   '352',   '375',   '431',   '746',   '747',   '815',&
       &'064',   '072',   '101',   '103',   '231',   '492',   '500',&
       &'768',   '920',   '   ',   '999']
  character(len=6), parameter, public :: PLANTS_PN(MAXSP_PN) = [character(len=6) :: &
       &'ABAM  ','ABCO  ','ABGR  ','ABLA  ','ABMA  ','PISI  ','ABPR  ',&
       &'CANO9 ','CADE27','PIEN  ','PICO  ','PIJE  ','PILA  ','PIMO3 ',&
       &'PIPO  ','PSME  ','SESE3 ','THPL  ','TSHE  ','TSME  ','ACMA3 ',&
       &'ALRU2 ','ALRH2 ','BEPA  ','CHCHC4','POTR5 ','POBAT ','QUGA4 ',&
       &'JUOC  ','LALY  ','PIAL  ','PIAT  ','TABR2 ','CONU4 ','CRATA ',&
       &'PREM  ','SALIX ','      ','2TREE ']

  ! SN native index order.
  character(len=4), parameter, public :: ALPHA_SN(MAXSP_SN) = [character(len=4) :: &
       &'FR ',   'JU ',   'PI ',   'PU ',   'SP ',   'SA ',   'SR ',&
       &'LL ',   'TM ',   'PP ',   'PD ',   'WP ',   'LP ',   'VP ',&
       &'BY ',   'PC ',   'HM ',   'FM ',   'BE ',   'RM ',   'SV ',&
       &'SM ',   'BU ',   'BB ',   'SB ',   'AH ',   'HI ',   'CA ',&
       &'HB ',   'RD ',   'DW ',   'PS ',   'AB ',   'AS ',   'WA ',&
       &'BA ',   'GA ',   'HL ',   'LB ',   'HA ',   'HY ',   'BN ',&
       &'WN ',   'SU ',   'YP ',   'MG ',   'CT ',   'MS ',   'MV ',&
       &'ML ',   'AP ',   'MB ',   'WT ',   'BG ',   'TS ',   'HH ',&
       &'SD ',   'RA ',   'SY ',   'CW ',   'BT ',   'BC ',   'WO ',&
       &'SO ',   'SK ',   'CB ',   'TO ',   'LK ',   'OV ',   'BJ ',&
       &'SN ',   'CK ',   'WK ',   'CO ',   'RO ',   'QS ',   'PO ',&
       &'BO ',   'LO ',   'BK ',   'WI ',   'SS ',   'BD ',   'EL ',&
       &'WE ',   'AE ',   'RL ',   'OS ',   'OH ',   'OT ']
  character(len=4), parameter, public :: FIA_SN(MAXSP_SN) = [character(len=4) :: &
       &'010',   '057',   '090',   '107',   '110',   '111',   '115',&
       &'121',   '123',   '126',   '128',   '129',   '131',   '132',&
       &'221',   '222',   '260',   '311',   '313',   '316',   '317',&
       &'318',   '330',   '370',   '372',   '391',   '400',   '450',&
       &'460',   '471',   '491',   '521',   '531',   '540',   '541',&
       &'543',   '544',   '552',   '555',   '580',   '591',   '601',&
       &'602',   '611',   '621',   '650',   '651',   '652',   '653',&
       &'654',   '660',   '680',   '691',   '693',   '694',   '701',&
       &'711',   '721',   '731',   '740',   '743',   '762',   '802',&
       &'806',   '812',   '813',   '819',   '820',   '822',   '824',&
       &'825',   '826',   '827',   '832',   '833',   '834',   '835',&
       &'837',   '838',   '901',   '920',   '931',   '950',   '970',&
       &'971',   '972',   '975',   '299',   '998',   '999']
  character(len=6), parameter, public :: PLANTS_SN(MAXSP_SN) = [character(len=6) :: &
       &'ABIES ','JUNIP ','PICEA ','PICL  ','PIEC2 ','PIEL  ','PIGL2 ',&
       &'PIPA2 ','PIPU5 ','PIRI  ','PISE  ','PIST  ','PITA  ','PIVI2 ',&
       &'TADI2 ','TAAS  ','TSUGA ','ACBA3 ','ACNE2 ','ACRU  ','ACSA2 ',&
       &'ACSA3 ','AESCU ','BETUL ','BELE  ','CACA18','CARYA ','CATAL ',&
       &'CELTI ','CECA4 ','COFL2 ','DIVI5 ','FAGR  ','FRAXI ','FRAM2 ',&
       &'FRNI  ','FRPE  ','GLTR  ','GOLA  ','HALES ','ILOP  ','JUCI  ',&
       &'JUNI  ','LIST2 ','LITU  ','MAGNO ','MAAC  ','MAGR4 ','MAVI2 ',&
       &'MAMA2 ','MALUS ','MORUS ','NYAQ2 ','NYSY  ','NYBI  ','OSVI  ',&
       &'OXAR  ','PEBO  ','PLOC  ','POPUL ','POGR4 ','PRSE2 ','QUAL  ',&
       &'QUCO2 ','QUFA  ','QUPA5 ','QULA2 ','QULA3 ','QULY  ','QUMA3 ',&
       &'QUMI  ','QUMU  ','QUNI  ','QUPR2 ','QURU  ','QUSH  ','QUST  ',&
       &'QUVE  ','QUVI  ','ROPS  ','SALIX ','SAAL5 ','TILIA ','ULMUS ',&
       &'ULAL  ','ULAM  ','ULRU  ','2TN   ','2TB   ','2TREE ']

  ! SO native index order.
  character(len=4), parameter, public :: ALPHA_SO(MAXSP_SO) = [character(len=4) :: &
       &'WP ','SP ','DF ','WF ','MH ','IC ','LP ','ES ','SH ','PP ',&
       &'WJ ','GF ','AF ','SF ','NF ','WB ','WL ','RC ','WH ','PY ',&
       &'WA ','RA ','BM ','AS ','CW ','CH ','WO ','WI ','GC ','MC ',&
       &'MB ','OS ','OH ']
  character(len=4), parameter, public :: FIA_SO(MAXSP_SO) = [character(len=4) :: &
       &'119','117','202','015','264','081','108','093','021','122',&
       &'064','017','019','011','022','101','073','242','263','231',&
       &'352','351','312','746','747','768','815','920','431','475',&
       &'478','299','998']
  character(len=6), parameter, public :: PLANTS_SO(MAXSP_SO) = [character(len=6) :: &
       &'PIMO3 ','PILA  ','PSME  ','ABCO  ','TSME  ',&
       &'CADE27','PICO  ','PIEN  ','ABSH  ','PIPO  ',&
       &'JUOC  ','ABGR  ','ABLA  ','ABAM  ','ABPR  ',&
       &'PIAL  ','LAOC  ','THPL  ','TSHE  ','TABR2 ',&
       &'ALRH2 ','ALRU2 ','ACMA3 ','POTR5 ','POBAT ',&
       &'PREM  ','QUGA4 ','SALIX ','CHCHC4','CELE3 ',&
       &'CEMOG ','2TN   ','2TB   ']

  ! TT native index order.
  character(len=4), parameter, public :: ALPHA_TT(MAXSP_TT) = [character(len=4) :: &
       &'WB ',   'LM ',   'DF ',   'PM ',   'BS ',&
       &'AS ',   'LP ',   'ES ',   'AF ',   'PP ',&
       &'UJ ',   'RM ',   'BI ',   'MM ',   'NC ',&
       &'MC ',   'OS ',   'OH ']
  character(len=4), parameter, public :: FIA_TT(MAXSP_TT) = [character(len=4) :: &
       &'101',   '113',   '202',   '133',   '096',&
       &'746',   '108',   '093',   '019',   '122',&
       &'065',   '066',   '322',   '321',   '749',&
       &'475',   '299',   '998']
  character(len=6), parameter, public :: PLANTS_TT(MAXSP_TT) = [character(len=6) :: &
       &'PIAL  ','PIFL2 ','PSME  ','PIMO  ','PIPU  ',&
       &'POTR5 ','PICO  ','PIEN  ','ABLA  ','PIPO  ',&
       &'JUOS  ','JUSC2 ','ACGR3 ','ACGL  ','POAN3 ',&
       &'CELE3 ','2TN   ','2TB   ']

  ! UT native index order.
  character(len=4), parameter, public :: ALPHA_UT(MAXSP_UT) = [character(len=4) :: &
       &'WB ',   'LM ',   'DF ',   'WF ',   'BS ',   'AS ',   'LP ',&
       &'ES ',   'AF ',   'PP ',   'PI ',   'WJ ',   'GO ',   'PM ',&
       &'RM ',   'UJ ',   'GB ',   'NC ',   'FC ',   'MC ',   'BI ',&
       &'BE ',   'OS ',   'OH ']
  character(len=4), parameter, public :: FIA_UT(MAXSP_UT) = [character(len=4) :: &
       &'101',   '113',   '202',   '015',   '096',   '746',   '108',&
       &'093',   '019',   '122',   '106',   '064',   '814',   '133',&
       &'066',   '065',   '142',   '749',   '748',   '475',   '322',&
       &'313',   '299',   '998']
  character(len=6), parameter, public :: PLANTS_UT(MAXSP_UT) = [character(len=6) :: &
       &'PIAL  ','PIFL2 ','PSME  ','ABCO  ','PIPU  ','POTR5 ','PICO  ',&
       &'PIEN  ','ABLA  ','PIPO  ','PIED  ','JUOC  ','QUGA  ','PIMO  ',&
       &'JUSC2 ','JUOS  ','PILO  ','POAN3 ','POFR2 ','CELE3 ','ACGR3 ',&
       &'ACNE2 ','2TN   ','2TB   ']

  ! WC native index order.
  character(len=4), parameter, public :: ALPHA_WC(MAXSP_WC) = [character(len=4) :: &
       &'SF ',   'WF ',   'GF ',   'AF ',   'RF ',   '   ',   'NF ',&
       &'YC ',   'IC ',   'ES ',   'LP ',   'JP ',   'SP ',   'WP ',&
       &'PP ',   'DF ',   'RW ',   'RC ',   'WH ',   'MH ',   'BM ',&
       &'RA ',   'WA ',   'PB ',   'GC ',   'AS ',   'CW ',   'WO ',&
       &'WJ ',   'LL ',   'WB ',   'KP ',   'PY ',   'DG ',   'HT ',&
       &'CH ',   'WI ',   '   ',   'OT ']
  character(len=4), parameter, public :: FIA_WC(MAXSP_WC) = [character(len=4) :: &
       &'011',   '015',   '017',   '019',   '020',   '   ',   '022',&
       &'042',   '081',   '093',   '108',   '116',   '117',   '119',&
       &'122',   '202',   '211',   '242',   '263',   '264',   '312',&
       &'351',   '352',   '375',   '431',   '746',   '747',   '815',&
       &'064',   '072',   '101',   '103',   '231',   '492',   '500',&
       &'768',   '920',   '   ',   '999']
  character(len=6), parameter, public :: PLANTS_WC(MAXSP_WC) = [character(len=6) :: &
       &'ABAM  ','ABCO  ','ABGR  ','ABLA  ','ABMA  ','      ','ABPR  ',&
       &'CANO9 ','CADE27','PIEN  ','PICO  ','PIJE  ','PILA  ','PIMO3 ',&
       &'PIPO  ','PSME  ','SESE3 ','THPL  ','TSHE  ','TSME  ','ACMA3 ',&
       &'ALRU2 ','ALRH2 ','BEPA  ','CHCHC4','POTR5 ','POBAT ','QUGA4 ',&
       &'JUOC  ','LALY  ','PIAL  ','PIAT  ','TABR2 ','CONU4 ','CRATA ',&
       &'PREM  ','SALIX ','      ','2TREE ']

  ! WS native index order.
  character(len=4), parameter, public :: ALPHA_WS(MAXSP_WS) = [character(len=4) :: &
       &'SP ',   'DF ',   'WF ',   'GS ',   'IC ',&
       &'JP ',   'RF ',   'PP ',   'LP ',   'WB ',&
       &'WP ',   'PM ',   'SF ',   'KP ',   'FP ',&
       &'CP ',   'LM ',   'MP ',   'GP ',   'WE ',&
       &'GB ',   'BD ',   'RW ',   'MH ',   'WJ ',&
       &'UJ ',   'CJ ',   'LO ',   'CY ',   'BL ',&
       &'BO ',   'VO ',   'IO ',   'TO ',   'GC ',&
       &'AS ',   'CL ',   'MA ',   'DG ',   'BM ',&
       &'MC ',   'OS ',   'OH ']
  character(len=4), parameter, public :: FIA_WS(MAXSP_WS) = [character(len=4) :: &
       &'117',   '202',   '015',   '212',   '081',&
       &'116',   '020',   '122',   '108',   '101',&
       &'119',   '133',   '011',   '103',   '104',&
       &'109',   '113',   '124',   '127',   '137',&
       &'142',   '201',   '211',   '264',   '064',&
       &'065',   '062',   '801',   '805',   '807',&
       &'818',   '821',   '839',   '631',   '431',&
       &'746',   '981',   '361',   '492',   '312',&
       &'475',   '299',   '998']
  character(len=6), parameter, public :: PLANTS_WS(MAXSP_WS) = [character(len=6) :: &
       &'PILA  ','PSME  ','ABCO  ','SEGI2 ','CADE27',&
       &'PIJE  ','ABMA  ','PIPO  ','PICO  ','PIAL  ',&
       &'PIMO3 ','PIMO  ','ABAM  ','PIAT  ','PIBA  ',&
       &'PICO3 ','PIFL2 ','PIRA2 ','PISA2 ','PIWA  ',&
       &'PILO  ','PSMA  ','SESE3 ','TSME  ','JUOC  ',&
       &'JUOS  ','JUCA7 ','QUAG  ','QUCH2 ','QUDO  ',&
       &'QUKE  ','QULO  ','QUWI2 ','LIDE3 ','CHCHC4',&
       &'POTR5 ','UMCA  ','ARME  ','CONU4 ','ACMA3 ',&
       &'CELE3 ','2TN   ','2TB   ']

contains

  pure function GET_SPECIES_CATALOG(CODE) result(CATALOG)
    character(len=2), intent(in) :: CODE
    type(SPECIES_CATALOG) :: CATALOG

    ! A catalog can be read before selection or while a stand is active.
    ! Leave it unallocated for an unknown variant.
    select case (CODE)
    case ('AK')
       CATALOG = SPECIES_CATALOG(ALPHA_AK,FIA_AK,PLANTS_AK)
    case ('BC')
       CATALOG = SPECIES_CATALOG(ALPHA_BC,FIA_BC,PLANTS_BC)
    case ('BM')
       CATALOG = SPECIES_CATALOG(ALPHA_BM,FIA_BM,PLANTS_BM)
    case ('CA')
       CATALOG = SPECIES_CATALOG(ALPHA_CA,FIA_CA,PLANTS_CA)
    case ('CI')
       CATALOG = SPECIES_CATALOG(ALPHA_CI,FIA_CI,PLANTS_CI)
    case ('CR')
       CATALOG = SPECIES_CATALOG(ALPHA_CR,FIA_CR,PLANTS_CR)
    case ('CS')
       CATALOG = SPECIES_CATALOG(ALPHA_CS,FIA_CS,PLANTS_CS)
    case ('EC')
       CATALOG = SPECIES_CATALOG(ALPHA_EC,FIA_EC,PLANTS_EC)
    case ('EM')
       CATALOG = SPECIES_CATALOG(ALPHA_EM,FIA_EM,PLANTS_EM)
    case ('IE')
       CATALOG = SPECIES_CATALOG(ALPHA_IE,FIA_IE,PLANTS_IE)
    case ('KT')
       CATALOG = SPECIES_CATALOG(ALPHA_KT,FIA_KT,PLANTS_KT)
    case ('LS')
       CATALOG = SPECIES_CATALOG(ALPHA_LS,FIA_LS,PLANTS_LS)
    case ('NC')
       CATALOG = SPECIES_CATALOG(ALPHA_NC,FIA_NC,PLANTS_NC)
    case ('NE')
       CATALOG = SPECIES_CATALOG(ALPHA_NE,FIA_NE,PLANTS_NE)
    case ('OC')
       CATALOG = SPECIES_CATALOG(ALPHA_OC,FIA_OC,PLANTS_OC)
    case ('ON')
       CATALOG = SPECIES_CATALOG(ALPHA_ON,FIA_ON,PLANTS_ON)
    case ('OP')
       CATALOG = SPECIES_CATALOG(ALPHA_OP,FIA_OP,PLANTS_OP)
    case ('PN')
       CATALOG = SPECIES_CATALOG(ALPHA_PN,FIA_PN,PLANTS_PN)
    case ('SN')
       CATALOG = SPECIES_CATALOG(ALPHA_SN,FIA_SN,PLANTS_SN)
    case ('SO')
       CATALOG = SPECIES_CATALOG(ALPHA_SO,FIA_SO,PLANTS_SO)
    case ('TT')
       CATALOG = SPECIES_CATALOG(ALPHA_TT,FIA_TT,PLANTS_TT)
    case ('UT')
       CATALOG = SPECIES_CATALOG(ALPHA_UT,FIA_UT,PLANTS_UT)
    case ('WC')
       CATALOG = SPECIES_CATALOG(ALPHA_WC,FIA_WC,PLANTS_WC)
    case ('WS')
       CATALOG = SPECIES_CATALOG(ALPHA_WS,FIA_WS,PLANTS_WS)
    end select
  end function GET_SPECIES_CATALOG

end module NATIVE_SPECIES_MOD
