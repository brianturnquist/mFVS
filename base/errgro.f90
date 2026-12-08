!==============================!
!   Process simulator errors   !
!==============================!
! BASE $Id$
! Checked home of ERRGRO and fvsGetICCode (MOD13a). Internal callers
! import them from this module, so the compiler checks their arguments;
! base/errgro_ext.f90 keeps the legacy external procedures.
! The !DEC$ export attributes are on those wrappers.
module ERRGRO_MOD
  implicit none
  private
  public :: ERRGRO, fvsGetICCode

contains

  subroutine ERRGRO (LRETRN,IERRN)
    use DBSERROR_MOD, only: DBSERROR
    use CMDLINE_MOD, only: fvsSetRtnCode
    use PLOT_MOD, only: NPLT
    use CONTRL_MOD, only: ICCODE, IREC1, IRECNT, IRECRD, JOSTND, LSTKNT, NSTKNT
    implicit none

    !     ERROR PROCESSOR FOR THE FOREST VEGETATION SIMULATOR.

    ! Common blocks
    include 'PRGPRM.f90'


    ! Variables
    logical :: LRETRN
    integer :: IERRN,IPTKNT,I
    character(len=12) :: PREF
    character(len=256) :: CMSG

    data PREF/'********   '/
    CMSG = ' '

    go to( 1100,1200,1300,1400,1500,1600,1700,1800,1900,2000, &
         & 2100,2200,2300,2400,2500,2600,2700,2800,2900,3000, &
         & 3100,3200,3300,3400,3500,3600,3700,3800,3900,4000, &
         & 4100,4200,4300,4400,4500,4600,4700,4800,4900,5000, &
         & 5100,5200,5300,5400,5500,5600,5700,5800,5900,6000, &
         & 6100,6200,6300,6400,6500), &
         & IERRN
    1100 continue
    !                        ERROR NUMBER 1
    write (JOSTND,1110) PREF,IRECNT
    write (CMSG,1111) IRECNT
    1110 format ( /A11,'FVS01 ERROR:  INVALID KEYWORD WAS SPECIFIED.', &
         & '  RECORDS READ=',I4)
    1111 format ('FVS01 ERROR:  INVALID KEYWORD WAS SPECIFIED.', &
         & '  RECORDS READ=',I4)
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    1200 continue
    !                        ERROR NUMBER 2
    write (JOSTND,1210) PREF,IRECNT
    write (CMSG,1211) IRECNT
    1210 format ( /A11,'FVS02 ERROR:  NO "STOP" RECORD IN KEYWORD FILE', &
         & ';  RECORDS READ=',I4,'; END-OF-FILE.')
    1211 format ('FVS02 ERROR:  NO "STOP" RECORD IN KEYWORD FILE', &
         & ';  RECORDS READ=',I4,'; END-OF-FILE.')
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    1300 continue
    !                        ERROR NUMBER 3
    write (JOSTND,1310) PREF
    write(CMSG,1311)
    1310 format ( /A11,'FVS03 WARNING:  FOREST CODE INDICATES THE', &
         & ' GEOGRAPHIC LOCATION IS OUTSIDE THE RANGE OF THE ', &
         & 'MODEL.  DEFAULT CODE IS USED.')
    1311 format ('FVS03 WARNING:  FOREST CODE INDICATES THE', &
         & ' GEOGRAPHIC LOCATION IS OUTSIDE THE RANGE OF THE ', &
         & 'MODEL.  DEFAULT CODE IS USED.')
    if (ICCODE .lt. 1) ICCODE = 1
    go to 9000
    1400 continue
    !                        ERROR NUMBER 4
    write (JOSTND,1410) PREF
    write (CMSG,1411)
    1410 format ( /A11,'FVS04 ERROR:  A REQUIRED PARAMETER IS MISSING', &
         & ' OR A PARAMETER IS INCORRECT; KEYWORD IGNORED.')
    1411 format ('FVS04 ERROR:  A REQUIRED PARAMETER IS MISSING', &
         & ' OR A PARAMETER IS INCORRECT; KEYWORD IGNORED.')
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    1500 continue
    !                        ERROR NUMBER 5
    write (JOSTND,1510) PREF
    write (CMSG,1511)
    1510 format ( /A11,'FVS05 ERROR: EXPRESSION IS TOO LONG.')
    1511 format ('FVS05 ERROR: EXPRESSION IS TOO LONG.')
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    1600 continue
    !                        ERROR NUMBER 6
    write (JOSTND,1610) PREF,IRECNT
    write (CMSG,1611) IRECNT
    1610 format ( /A11,'FVS06 ERROR:  KEYWORD RECORD WAS INCORRECTLY', &
         & ' READ. RECORDS READ=',I4)
    1611 format ('FVS06 ERROR:  KEYWORD RECORD WAS INCORRECTLY', &
         & ' READ. RECORDS READ=',I4)
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    1700 continue
    !                        ERROR NUMBER 7
    write (JOSTND,1710) PREF
    write (CMSG,1711)
    1710 format ( /A11,'FVS07 WARNING:  A TREEFMT OR SPCODES RECORD', &
         & ' FOLLOWS A TREEDATA RECORD.')
    1711 format ('FVS07 WARNING:  A TREEFMT OR SPCODES RECORD', &
         & ' FOLLOWS A TREEDATA RECORD.')
    if (ICCODE .lt. 1) ICCODE = 1
    go to 9000
    1800 continue
    !                        ERROR NUMBER 8
    write (JOSTND,1810) PREF,IREC1,IRECRD,NPLT
    write (CMSG,1811) IREC1,IRECRD,NPLT
    1810 format ( /A11,'FVS08 WARNING:  TOO FEW PROJECTABLE TREE RECORDS.', &
         & '  PROJECTABLE RECORDS:',I2,';',/,28X,'TREE RECORDS:',I4, &
         & ';  STAND ID: ',A26)
    1811 format ('FVS08 WARNING:  TOO FEW PROJECTABLE TREE RECORDS.', &
         & '  PROJECTABLE RECORDS:',I2,'; TREE RECORDS:',I4, &
         & '; STAND ID: ',A26)
    if (ICCODE .lt. 1) ICCODE = 1
    go to 9000
    1900 continue
    !                        ERROR NUMBER 9
    IPTKNT = LSTKNT-1
    write (JOSTND,1910) PREF,IPTKNT,NSTKNT
    write (CMSG,1911) IPTKNT,NSTKNT
    1910 format ( /A11,'FVS09 WARNING:  PLOT COUNTS DO NOT MATCH ', &
         & 'DATA ON THE DESIGN RECORD; DESIGN RECORD DATA USED.',/ &
         & T29,'PLOT COUNT=',I4,'; NONSTOCKABLE COUNT=',I4)
    1911 format ('FVS09 WARNING:  PLOT COUNTS DO NOT MATCH ', &
         & 'DATA ON THE DESIGN RECORD; DESIGN RECORD DATA USED.', &
         & 'PLOT COUNT=',I4,'; NONSTOCKABLE COUNT=',I4)
    if (ICCODE .lt. 1) ICCODE = 1
    go to 9000
    2000 continue
    !                        ERROR NUMBER 10
    write (JOSTND,2010) PREF
    write (CMSG,2011)
    2010 format ( /A11,'FVS10 ERROR:  OPTION/ACTIVITY STORAGE AREA IS', &
         & ' FULL;  REQUEST(S) IGNORED.')
    2011 format ('FVS10 ERROR:  OPTION/ACTIVITY STORAGE AREA IS', &
         & ' FULL;  REQUEST(S) IGNORED.')
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    2100 continue
    !                        ERROR NUMBER 11
    write (JOSTND,2110) PREF
    write (CMSG,2111)
    2110 format ( /A11,'FVS11 ERROR:  REQUESTED EXTENSION IS NOT PART', &
         & ' OF THIS PROGRAM.')
    2111 format ('FVS11 ERROR:  REQUESTED EXTENSION IS NOT PART', &
         & ' OF THIS PROGRAM.')
    if (ICCODE .lt. 3) ICCODE = 3
    go to 9000
    2200 continue
    !                        ERROR NUMBER 12
    write (JOSTND,2210) PREF
    write (CMSG,2211)
    2210 format ( /A11,'FVS12 ERROR:  ERROR COMPILING EXPRESSION RENDERS', &
         & ' IT USELESS.  IT WILL BE IGNORED.')
    2211 format ('FVS12 ERROR:  ERROR COMPILING EXPRESSION RENDERS', &
         & ' IT USELESS.  IT WILL BE IGNORED.')
    if (ICCODE.lt.2) ICCODE = 2
    go to 9000
    2300 continue
    !                        ERROR NUMBER 13
    write (JOSTND,2310) PREF,IRECRD,LSTKNT
    write (CMSG,2311) IRECRD,LSTKNT
    2310 format ( /A11,'FVS13 ERROR:  THE MAXIMUM NUMBER OF USEABLE ', &
         & 'TREE RECORDS HAVE BEEN PROCESSED.  NUMBER READ =',I6, &
         & '; PLOT COUNT =',I3)
    2311 format ('FVS13 ERROR:  THE MAXIMUM NUMBER OF USEABLE ', &
         & 'TREE RECORDS HAVE BEEN PROCESSED.  NUMBER READ =',I6, &
         & '; PLOT COUNT =',I3)
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    2400 continue
    !                        ERROR NUMBER 14
    write(JOSTND,2410) PREF
    write(CMSG,2411)
    2410 format( /A11,'FVS14 WARNING: HABITAT/PLANT ASSOCIATION/ECOREGION', &
         & ' CODE WAS NOT RECOGNIZED; HABITAT/PLANT ', &
         & 'ASSOCIATION/ECOREGION SET TO DEFAULT CODE.')
    2411 format('FVS14 WARNING: HABITAT/PLANT ASSOCIATION/ECOREGION', &
         & ' CODE WAS NOT RECOGNIZED; HABITAT/PLANT ', &
         & 'ASSOCIATION/ECOREGION SET TO DEFAULT CODE.')
    if (ICCODE .lt. 1) ICCODE = 1
    go to 9000
    2500 continue
    !                        ERROR NUMBER 15
    write (JOSTND,2510) PREF
    write (CMSG,2511)
    2510 format ( /A11,'FVS15 ERROR:  ATTEMPT TO REDEFINE A RESERVED ', &
         & 'VARIABLE.  EXPRESSION IGNORED.')
    2511 format ('FVS15 ERROR:  ATTEMPT TO REDEFINE A RESERVED ', &
         & 'VARIABLE.  EXPRESSION IGNORED.')
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    2600 continue
    !                        ERROR NUMBER 16
    write (JOSTND,2610) PREF,IRECNT
    write (CMSG,2611) IRECNT
    2610 format ( /A11,'FVS16 ERROR:  KEYWORD ENTERED IS USED IN ', &
         & 'WRONG CONTEXT AND WAS IGNORED.  RECORDS READ=',I4)
    2611 format ('FVS16 ERROR:  KEYWORD ENTERED IS USED IN ', &
         & 'WRONG CONTEXT AND WAS IGNORED.  RECORDS READ=',I4)
    if (ICCODE.lt.2) ICCODE = 2
    go to 9000
    2700 continue
    !                        ERROR NUMBER 17
    write (JOSTND,2710) PREF
    write (CMSG,2711)
    2710 format ( /A11,'FVS17 ERROR:  EVENT MONITOR STORAGE AREA IS FULL.')
    2711 format ('FVS17 ERROR:  EVENT MONITOR STORAGE AREA IS FULL.')
    if (ICCODE.lt.2) ICCODE = 2
    go to 9000
    2800 continue
    !                        ERROR NUMBER 18
    write (JOSTND,2810) PREF
    write (CMSG,2811)
    2810 format ( /A11,'FVS18 ERROR:  ATTEMPT TO SCHEDULE A GROUP OF ', &
         & 'ACTIVITIES FAILED.')
    2811 format ('FVS18 ERROR:  ATTEMPT TO SCHEDULE A GROUP OF ', &
         & 'ACTIVITIES FAILED.')
    if (ICCODE.lt.3) ICCODE = 3
    go to 9000
    2900 continue
    !                        ERROR NUMBER 19
    write (JOSTND,2910) PREF
    write (CMSG,2911)
    2910 format( /A11,'FVS19 ERROR:  INCORRECT RECORD TYPE OR END OF ', &
         & 'DATA FOUND WHILE READING SAMPLE TREE SCRATCH FILE.')
    2911 format('FVS19 ERROR:  INCORRECT RECORD TYPE OR END OF ', &
         & 'DATA FOUND WHILE READING SAMPLE TREE SCRATCH FILE.')
    if (ICCODE .lt. 4) ICCODE = 4
    go to 9000
    3000 continue
    !                        ERROR NUMBER 20
    write (JOSTND,3010) PREF
    write (CMSG,3011)
    3010 format( /A11,'FVS20 WARNING:  SAMPLE TREE AND STAND ATTRIBUTE', &
         & ' TABLE SCRATCH FILE IS EMPTY; TABLE NOT PRINTED.')
    3011 format('FVS20 WARNING:  SAMPLE TREE AND STAND ATTRIBUTE', &
         & ' TABLE SCRATCH FILE IS EMPTY; TABLE NOT PRINTED.')
    if (ICCODE .lt. 1) ICCODE = 1
    go to 9000
    3100 continue
    !                        ERROR NUMBER 21
    write (JOSTND,3110) PREF
    write (CMSG,3111)
    3110 format ( /A11,'FVS21 ERROR:  AN EXPRESSION ', &
         & 'WAS INCORRECTLY COMPUTED; ANSWER IS IGNORED.')
    3111 format ('FVS21 ERROR:  AN EXPRESSION ', &
         & 'WAS INCORRECTLY COMPUTED; ANSWER IS IGNORED.')
    if (ICCODE .lt. 1) ICCODE = 2
    go to 9000
    3200 continue
    !                        ERROR NUMBER 22
    write (JOSTND,3210) PREF
    write (CMSG,3211)
    3210 format( /A11,'FVS22 ERROR:  OVER 9 ALTERNATIVE ACTIVITY GROUPS ', &
         & 'SPECIFIED, CURRENT GROUP MAY NOT BE SCHEDULED.')
    3211 format('FVS22 ERROR:  OVER 9 ALTERNATIVE ACTIVITY GROUPS ', &
         & 'SPECIFIED, CURRENT GROUP MAY NOT BE SCHEDULED.')
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    3300 continue
    !                        ERROR NUMBER 23
    write(JOSTND,3310) PREF
    write(CMSG,3311)
    3310 format( /A11,'FVS23 WARNING:  PLANT ASSOCIATION (FIELD 2) NOT ', &
         & 'RECOGNIZED.')
    3311 format('FVS23 WARNING:  PLANT ASSOCIATION (FIELD 2) NOT ', &
         & 'RECOGNIZED.')
    if (ICCODE .lt. 1) ICCODE = 1
    go to 9000
    3400 continue
    !                        ERROR NUMBER 24
    write(JOSTND,3410) PREF
    write(CMSG,3411)
    3410 format( /A11,'FVS24 WARNING:  MODEL TYPE (FIELD 2) NOT ', &
         & 'RECOGNIZED.')
    3411 format('FVS24 WARNING:  MODEL TYPE (FIELD 2) NOT ', &
         & 'RECOGNIZED.')
    if (ICCODE .lt. 1) ICCODE = 1
    go to 9000
    !                        ERROR NUMBER 25
    3500 continue
    write(JOSTND,3510) PREF
    write(CMSG,3511)
    3510 format( /A11,'FVS25 ERROR:  INCORRECT USE/PLACEMENT OF PARMS;', &
         & ' KEYWORD IGNORED.')
    3511 format('FVS25 ERROR:  INCORRECT USE/PLACEMENT OF PARMS;', &
         & ' KEYWORD IGNORED.')
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    3600 continue
    !                        ERROR NUMBER 26
    write(JOSTND,3610) PREF
    write(CMSG,3611)
    3610 format( /A11,'FVS26 ERROR:  GENERAL REPORTS SCRATCH FILE CAN', &
         & ' NOT BE OPENED.')
    3611 format('FVS26 ERROR:  GENERAL REPORTS SCRATCH FILE CAN', &
         & ' NOT BE OPENED.')
    if (ICCODE .lt. 3) ICCODE = 3
    go to 9000
    3700 continue
    !                        ERROR NUMBER 27
    write (JOSTND,3710) PREF
    write (CMSG,3711)
    3710 format ( /A11,'FVS27 WARNING:  CALCULATED CALIBRATION VALUE ', &
         & 'OUTSIDE REASONABLE RANGE. CALIBRATION OF THIS SPECIES ', &
         & 'BEING TURNED OFF.')
    3711 format ('FVS27 WARNING:  CALCULATED CALIBRATION VALUE ', &
         & 'OUTSIDE REASONABLE RANGE. CALIBRATION OF THIS SPECIES ', &
         & 'BEING TURNED OFF.')
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    3800 continue
    !                        ERROR NUMBER 28
    write (JOSTND,3810) PREF
    write (CMSG,3811)
    3810 format ( /A11,'FVS28 ERROR:  MAXIMUM NUMBER OF 30 SPECIES GROUPS', &
         & ' HAS ALREADY BEEN DEFINED; KEYWORD IGNORED.')
    3811 format ('FVS28 ERROR:  MAXIMUM NUMBER OF 30 SPECIES GROUPS', &
         & ' HAS ALREADY BEEN DEFINED; KEYWORD IGNORED.')
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    3900 continue
    !                        ERROR NUMBER 29
    write (JOSTND,3910) PREF
    write (CMSG,3911)
    3910 format ( /A11,'FVS29 ERROR:  A SPECIES CODE WAS NOT RECOGNIZED.', &
         & ' THIS SPECIES WILL BE IGNORED.')
    3911 format ('FVS29 ERROR:  A SPECIES CODE WAS NOT RECOGNIZED.', &
         & ' THIS SPECIES WILL BE IGNORED.')
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    4000 continue
    !                        ERROR NUMBER 30
    write (JOSTND,4010) PREF
    write (CMSG,4011)
    4010 format ( /A11,'FVS30 ERROR:  KEYWORD WAS USED OUT OF REQUIRED', &
         & ' SEQUENCE AND IS IGNORED.')
    4011 format ('FVS30 ERROR:  KEYWORD WAS USED OUT OF REQUIRED', &
         & ' SEQUENCE AND IS IGNORED.')
    if (ICCODE .lt. 2) ICCODE = 2
    goto 9000
    !                        ERROR NUMBER 31
    4100 continue
    write(JOSTND,4110) PREF
    write(CMSG,4111)
    4110 format( /A11,'FVS31 ERROR:  .KCP OR .ADD FILE CAN NOT BE OPENED.')
    4111 format('FVS31 ERROR:  .KCP OR .ADD FILE CAN NOT BE OPENED.')
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    !                        ERROR NUMBER 32
    4200 continue
    write(JOSTND,4210) PREF
    write(CMSG,4211)
    4210 format( /A11,'FVS32 WARNING:  PV REFERENCE CODE WAS NOT ', &
         & 'RECOGNIZED; HABITAT/PLANT ASSOCIATION/ECOREGION ', &
         & 'SET TO DEFAULT CODE.')
    4211 format('FVS32 WARNING:  PV REFERENCE CODE WAS NOT ', &
         & 'RECOGNIZED; HABITAT/PLANT ASSOCIATION/ECOREGION ', &
         & 'SET TO DEFAULT CODE.')
    if (ICCODE .lt. 1) ICCODE = 1
    go to 9000
    !                        ERROR NUMBER 33
    4300 continue
    write(JOSTND,4310) PREF
    write(CMSG,4311)
    4310 format( /A11,'FVS33 WARNING:  PV CODE WAS NOT ', &
         & 'RECOGNIZED; HABITAT/PLANT ASSOCIATION/ECOREGION ', &
         & 'SET TO DEFAULT CODE.')
    4311 format('FVS33 WARNING:  PV CODE WAS NOT ', &
         & 'RECOGNIZED; HABITAT/PLANT ASSOCIATION/ECOREGION ', &
         & 'SET TO DEFAULT CODE.')
    if (ICCODE .lt. 1) ICCODE = 1
    go to 9000
    !                        ERROR NUMBER 34
    4400 continue
    write(JOSTND,4410) PREF
    write(CMSG,4411)
    4410 format( /A11,'FVS34 WARNING:  PV CODE/PV REFERENCE CODE ', &
         & 'COMBINATION WAS NOT RECOGNIZED; HABITAT/PLANT ', &
         & 'ASSOCIATION/ECOREGION SET TO DEFAULT CODE.')
    4411 format('FVS34 WARNING:  PV CODE/PV REFERENCE CODE ', &
         & 'COMBINATION WAS NOT RECOGNIZED; HABITAT/PLANT ', &
         & 'ASSOCIATION/ECOREGION SET TO DEFAULT CODE.')
    if (ICCODE .lt. 1) ICCODE = 1
    go to 9000
    !                        ERROR NUMBER 35
    4500 continue
    write(JOSTND,4510)  PREF
    write(CMSG,4511)
    4510 format( /A11,'FVS35 WARNING:  THE NUMBER OF NONSTOCKABLE ', &
         & 'PLOTS EQUALS THE TOTAL NUMBER OF PLOTS. ', &
         & /T29,'NUMBER OF NONSTOCKABLE PLOTS SET TO ZERO.')
    4511 format('FVS35 WARNING:  THE NUMBER OF NONSTOCKABLE ', &
         & 'PLOTS EQUALS THE TOTAL NUMBER OF PLOTS. ', &
         & 'NUMBER OF NONSTOCKABLE PLOTS SET TO ZERO.')
    if (ICCODE .lt. 1) ICCODE = 1
    go to 9000
    !                        ERROR NUMBER 36
    4600 continue
    write(JOSTND,4610)  PREF
    write(CMSG,4611)
    4610 format( /A11,'FVS36 WARNING:  EXCESSIVE TREE HEIGHT: UNABLE TO ', &
         & 'CALCULATE VOLUME FOR TREE RECORD, VOLUME SET TO ZERO')
    4611 format('FVS36 WARNING:  EXCESSIVE TREE HEIGHT: UNABLE TO ', &
         & 'CALCULATE VOLUME FOR TREE RECORD, VOLUME SET TO ZERO')
    if (ICCODE .lt. 1) ICCODE = 1
    go to 9000
    !                        ERROR NUMBER 37
    4700 continue
    write (JOSTND,4710) PREF
    write (CMSG,4711)
    4710 format ( /A11,'FVS37 ERROR:  MAXIMUM NUMBER OF 30 POINT GROUPS', &
         & ' HAS ALREADY BEEN DEFINED; KEYWORD IGNORED.')
    4711 format ('FVS37 ERROR:  MAXIMUM NUMBER OF 30 POINT GROUPS', &
         & ' HAS ALREADY BEEN DEFINED; KEYWORD IGNORED.')
    if (ICCODE .lt. 2) ICCODE = 2
    go to 9000
    !                        ERROR NUMBER 38
    4800 continue
    write (JOSTND,4810) PREF
    write (CMSG,4811)
    4810 format ( /A11,'FVS38 ERROR:  MORE PLOTS FOUND IN TREE DATA ', &
         & 'THAN SPECIFIED IN STAND DATA; PROJECTION TERMINATED.')
    4811 format ('FVS38 ERROR:  MORE PLOTS FOUND IN TREE DATA ', &
         & 'THAN SPECIFIED IN STAND DATA; PROJECTION TERMINATED.')
    if (ICCODE .lt. 3) ICCODE = 3
    go to 9000
    !                        ERROR NUMBER 39
    4900 continue
    write(JOSTND,4910)  PREF
    write(CMSG,4911)
    4910 format( /A11,'FVS39 ERROR:  USER DEFINED COMPUTE VARIABLE NAME ', &
         & 'CONTAINS INVALID SPECIAL CHARACTERS. PROJECTION TERMINATED.')
    4911 format('FVS39 ERROR:  USER DEFINED COMPUTE VARIABLE NAME ', &
         & 'CONTAINS INVALID SPECIAL CHARACTERS. PROJECTION TERMINATED.')
    if (ICCODE .lt. 3) ICCODE = 3
    go to 9000

    !                        ERROR NUMBER 40
    5000 continue
    write(JOSTND,5010)  PREF
    write(CMSG,5011)
    5010 format( /A11,'FVS40 WARNING:  TREE RECORD REPRESENTING GREATER ', &
         & 'THAN 1000 TPA ENCOUNTERED. MAY CAUSE MATHEMATICAL ERRORS.')
    5011 format('FVS40 WARNING:  TREE RECORD REPRESENTING GREATER ', &
         & 'THAN 1000 TPA ENCOUNTERED. MAY CAUSE MATHEMATICAL ERRORS.')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 41
    5100 continue
    write(JOSTND,5110)  PREF
    write(CMSG,5111)
    5110 format( /A11,'FVS41 WARNING:  INITIAL STAND STOCKING IS MORE ', &
         & 'THAN 5% ABOVE LIMIT, SDI MAXIMUM RESET.')
    if (ICCODE .lt. 2) ICCODE = 1
    5111 format('FVS41 WARNING:  INITIAL STAND STOCKING IS MORE ', &
         & 'THAN 5% ABOVE LIMIT, SDI MAXIMUM RESET.')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 42
    5200 continue
    write(JOSTND,5210)  PREF
    write(CMSG,  5211)
    5210 format( /A11,'FVS42 WARNING: IMPROPER FIELD INPUT IDENTIFIED. ', &
         & 'DEFAULT VALUE FOR FIELD WILL BE USED')
    5211 format('FVS42 WARNING: IMPROPER FIELD INPUT IDENTIFIED. ', &
         & 'DEFAULT VALUE FOR FIELD WILL BE USED')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 43
    5300 continue
    write(JOSTND,5310)  PREF
    write(CMSG,  5311)

    5310 format( /A11,'FVS43 WARNING: FIAVBC REQUESTED ', &
         & 'BUT ECODIVISION CODE NOT RECOGNIZED OR MISSING. ', &
         & 'USING "0000" BY DEFAULT')
    5311 format('FVS43 WARNING: FIAVBC REQUESTED ', &
         & 'BUT ECODIVISION CODE NOT RECOGNIZED OR MISSING. ', &
         & 'USING "0000" BY DEFAULT')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 44
    5400 continue
    write(JOSTND,5410)  PREF
    write(CMSG,  5411)

    5410 format( /A11,'FVS44 WARNING: STATE CODE MISSING FROM INPUT.  ', &
         & 'DEFAULT WOODLAND VOLUME EQUATIONS WILL BE USED FOR FIAVBC.')
    5411 format('FVS44 WARNING: STATE CODE MISSING FROM INPUT.  ', &
         & 'DEFAULT WOODLAND VOLUME EQUATIONS WILL BE USED  FOR FIAVBC.')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 45
    5500 continue
    write(JOSTND,5510)  PREF
    write(CMSG,  5511)

    5510 format( /A11,'FVS45 WARNING: BFVOLEQU KEYWORD NO LONGER ACTIVE')
    5511 format('FVS45 WARNING: BFVOLEQU KEYWORD NO LONGER ACTIVE')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 46
    5600 continue
    write(JOSTND,5610)  PREF
    write(CMSG,  5611)

    5610 format( /A11,'FVS46 WARNING: CFVOLEQU KEYWORD NO LONGER ACTIVE')
    5611 format('FVS46 WARNING: CFVOLEQU KEYWORD NO LONGER ACTIVE')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 47
    5700 continue
    write(JOSTND,5710)  PREF
    write(CMSG,  5711)

    5710 format( /A11,'FVS47 WARNING: A DEPRECATED BOARD-FOOT VOLUME ', &
         & 'COMPUTATION METHOD HAS BEEN REQUESTED.  ',/T12, &
         & 'METHOD CODE 6 (NATIONAL VOLUME ESTIMATOR LIBRARY) WILL BE ', &
         & 'USED BY DEFAULT.' )
    5711 format('FVS47 WARNING: A DEPRECATED BOARD-FOOT VOLUME ', &
         & 'COMPUTATION METHOD HAS BEEN REQUESTED.  ', &
         & 'METHOD CODE 6 (NATIONAL VOLUME ESTIMATOR LIBRARY) WILL BE ', &
         & 'USED BY DEFAULT.' )
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 48
    5800 continue
    write(JOSTND,5810)  PREF
    write(CMSG,  5811)

    5810 format( /A11,'FVS48 WARNING: A DEPRECATED CUBIC FOOT VOLUME ', &
         & 'COMPUTATION METHOD HAS BEEN REQUESTED.  ',/T12, &
         & 'METHOD CODE 6 (NATIONAL VOLUME ESTIMATOR LIBRARY) WILL BE ', &
         & 'USED BY DEFAULT.' )
    5811 format('FVS48 WARNING: A DEPRECATED CUBIC FOOT VOLUME ', &
         & 'COMPUTATION METHOD HAS BEEN REQUESTED.  ', &
         & 'METHOD CODE 6 (NATIONAL VOLUME ESTIMATOR LIBRARY) WILL BE ', &
         & 'USED BY DEFAULT.' )
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 49
    5900 continue
    write(JOSTND,5910)  PREF
    write(CMSG,  5911)

    5910 format(/A11,'FVS49 WARNING: VOLUME KEYWORD HAS BEEN RECOGNIZED '/, &
         & T12,'BUT HAS BEEN DEACTIVATED BY A PREVIOUS CALL TO USE FIAVBC ', &
         & /T12,'FOR COMPUTATION OF CUBIC FOOT VOLUMES')
    5911 format('FVS49 WARNING: VOLUME KEYWORD HAS BEEN RECOGNIZED ', &
         & 'BUT HAS BEEN DEACTIVATED BY A PREVIOUS CALL TO USE FIAVBC ', &
         & 'FOR COMPUTATION OF CUBIC FOOT VOLUMES')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 50 PREVENT DEFECT CALLS WHEN FIAVBC ACTIVE
    6000 continue
    write(JOSTND,6010)  PREF
    write(CMSG,  6011)

    6010 format( /A11,'FVS50 WARNING: DEFECT / MCDEFECT / MCFDLN KEYWORD ', &
         & 'HAS BEEN RECOGNIZED ',/T12, &
         & 'BUT HAS BEEN DEACTIVATED BY A PREVIOUS CALL TO USE FIAVBC ', &
         & 'FOR COMPUTATION OF CUBIC FOOT VOLUMES.',/T12, &
         & 'SETTING BOARD FOOT VALUES WITH DEFECT KEYWORD IS PERMITTED.')
    6011 format('FVS50 WARNING: DEFECT / MCDEFECT / MCFDLN ', &
         & 'KEYWORD HAS BEEN RECOGNIZED ', &
         & 'BUT HAS BEEN DEACTIVATED BY A PREVIOUS CALL TO USE FIAVBC ', &
         & 'FOR COMPUTATION OF CUBIC FOOT VOLUMES. SETTING BOARD FOOT ', &
         & 'VALUES WITH DEFECT KEYWORD IS PERMITTED.')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 51 NOTIFY USER OF BOARD FOOT BFFDLN FUNCTION WHEN FIAVBC ACTIVE
    6100 continue
    write(JOSTND,6110)  PREF
    write(CMSG,  6111)

    6110 format(/A11,'FVS51 WARNING: BFFDLN KEYWORD HAS BEEN RECOGNIZED.', &
         & /T12,'DUE A PREVIOUS CALL TO USE FIAVBC, ', &
         & 'BFFDLN WILL ONLY APPLY TO COMPUTATION OF BOARD FOOT VOLUMES', &
         & /T12,'BUT WILL NOT AFFECT CUBIC SAWLOG VOLUMES')
    6111 format('FVS51 WARNING: BFFDLN KEYWORD HAS BEEN RECOGNIZED. ', &
         & 'DUE A PREVIOUS CALL TO USE FIAVBC, BFFDLN WILL ONLY APPLY TO ', &
         & 'COMPUTATION OF BOARD FOOT VOLUMES BUT WILL NOT AFFECT CUBIC ', &
         & 'SAWLOG VOLUMES')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 52 NOTIFY USER OF FIAVBC DATABASE CALL WITHOUT FIAVBC CALL
    6200 continue
    write(JOSTND,6210)  PREF
    write(CMSG,  6211)

    6210 format(/A11,'FVS52 WARNING: USE OF DATABASE KEYWORDS ', &
         & 'VBCSUMDB, VBCTRLDB, VBCCUTDB, VBCATRDB', &
         & /T12,'MUST INCLUDE USE OF BASE KEYWORD FIAVBC.')

    6211 format('FVS52 WARNING: USE OF DATABASE KEYWORDS ', &
         & 'VBCSUMDB, VBCTRLDB, VBCCUTDB, VBCATRDB', &
         & 'MUST INCLUDE USE OF BASE KEYWORD FIAVBC.')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 53 NOTIFY USER OF INVALID ATTEMPT TO SET SCUFT MINHARVEST
    6300 continue
    write(JOSTND,6310)  PREF
    write(CMSG,  6311)

    6310 format(/A11,'FVS53 WARNING: INVALID ATTEMPT TO SET SCUFT IN ', &
         & 'MINHARV KEYWORD.  VALUE WILL BE IGNORED.')

    6311 format('FVS53 WARNING: INVALID ATTEMPT TO SET SCUFT IN ', &
         & 'MINHARV KEYWORD.  VALUE WILL BE IGNORED.')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 54 NOTIFY USER OF INVALID SITE INDEX / SPECIES
    6400 continue
    write(JOSTND,6410)  PREF
    write(CMSG,  6411)

    6410 format( /A11,'FVS54 WARNING: INVALID SITE INDEX / SITE SPECIES ', &
         & 'CODE USED.  DEFAULT VALUE HAS BEEN USED')

    6411 format('FVS54 WARNING: INVALID SITE INDEX / SITE SPECIES ', &
         & 'CODE USED.  DEFAULT VALUE HAS BEEN USED')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    !                        ERROR NUMBER 55 VOLUME KEYWORD CAN NOT BE SCHEDULED
    6500 continue
    write(JOSTND,6510)  PREF
    write(CMSG,  6511)

    6510 format( /A11,'FVS55 WARNING: VOLUME, BFVOLUME AND VOLEQNUM ', &
         & 'APPLY FROM THE START OF THE RUN.'/T13,'THE DATE/CYCLE ', &
         & 'AND ANY IF CONDITIONS ARE IGNORED.')

    6511 format('FVS55 WARNING: VOLUME, BFVOLUME AND VOLEQNUM ', &
         & 'APPLY FROM THE START OF THE RUN. THE DATE/CYCLE ', &
         & 'AND ANY IF CONDITIONS ARE IGNORED.')
    if (ICCODE .lt. 2) ICCODE = 1
    go to 9000

    9000 continue
    call DBSERROR(NPLT,CMSG)
    if (LRETRN) return
    call fvsSetRtnCode(ICCODE)
    return

    entry fvsGetICCode(I)
    I = ICCODE
    return

  end subroutine ERRGRO

end module ERRGRO_MOD
