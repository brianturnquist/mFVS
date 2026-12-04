!=====================================!
!   Initialize species site indices   !
!=====================================!
! NE $Id$
! NE implementation of SITSET (MOD12 + SP10), renamed SITSET_NE. The NE
! BINDIMPL routine binds it to the dispatcher in dispatch/sitset_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module SITSET_NE_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_NE
  implicit none
  private
  public :: SITSET_NE

contains

  subroutine SITSET_NE
    use VARCFG_MOD, only: CFG_MAXSP
    use NVBEQDEF_MOD, only: NVBEQDEF
    use NVB_REGION_CHECK_MOD, only: NVB_REGION_CHECK
    use VOLEQDEF_MOD, only: VOLEQDEF
    use DBCHK_MOD, only: DBCHK
    use GHEADS_MOD, only: FIAHEAD, VOLEQHEAD
    use COEFFS_MOD, only: HT1, HT2
    use VOLSTD_MOD, only: VEQNNB, VEQNNC, BFMIND, BFTOPD
    use PLOT_MOD, only: FIAJSP, NSP, IFOR, ISISP, KODFOR, PMSDIU, SDIDEF, SITEAR
    use CONTRL_MOD, only: LFIA, LFIANVB, ICYC, JOSTND, METHB, METHC, BAMAX, DBHMIN, TOPD, &
         &SCFMIND, SCFTOPD
    implicit none

    ! THIS SUBROUTINE LOADS THE SITEAR ARRAY WITH A SITE INDEX FOR EACH
    ! SPECIES WHICH WAS NOT ASSIGNED A SITE INDEX BY KEYWORD.

    ! EQUATIONS AND COEFFICIENTS FOR THIS SUBROUTINE COME FROM 'SITE INDEX
    ! CONVERSION EQUATIONS FOR THE NORTHEAST' BY DON HILT.  FILE REPORT
    ! NUMBER 1: RESEARCH WORK UNIT FS-NE-4153.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    real    :: SICOEF(28,28),SDICON(MAXSP)
    integer :: IPOINT(MAXSP)
    integer :: I,J,ISPC,JSITE,JSPC,JJ,K
    logical :: DEBUG
    character(len=2) :: FORST
    character(len=2) :: DIST
    character(len=2) :: PROD
    character(len=2) :: VAR
    character(len=11) :: VOLEQ
    integer :: IFIASP,ERRFLAG,IREGN,KFORST

    !  LOAD SDI MAXIMUM VALUES

    data SDICON(1:MAXSP_TABLE) /&
         &655., 387., 412., 506., 412., 500., 412., 505., 529., 480.,&
         &499., 771., 771., 354., 354., 510., 518., 529., 356., 490.,&
         &398., 398., 310., 408., 354., 421., 371., 371., 590., 369.,&
         &350., 400., 466., 466., 302., 276., 302., 302., 230., 364.,&
         &414., 408., 423., 414., 408., 478., 430., 415., 562., 384.,&
         &648., 520., 648., 384., 361., 423., 336., 311., 361., 315.,&
         &370., 365., 455., 417., 361., 336., 414., 342., 370., 405.,&
         &492., 371., 371., 400., 420., 147., 155., 283., 283., 404.,&
         &492., 492., 422., 726., 430., 164., 164., 499., 315., 343.,&
         &447., 492., 526., 526., 282., 282., 227., 257., 344., 243.,&
         &343., 657., 375., 257., 463., 304., 463., 463./

    !  LOAD SITE INDEX CONVERSION COEFFICIENTS

    data ((SICOEF(I,J),I = 1,28),J = 1,28)/&
         &0.000,-3.200,-3.200,-3.200, 1.000, 1.000, 1.000, 1.000,&
         &5.632, 0.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000,-3.200,5.632,&
         &1.000, 0.000, 0.000, 0.000, 1.000, 1.000, 1.000, 1.000,&
         &3.632, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 0.000, 3.632,&
         &1.000, 0.000, 0.000, 0.000, 1.000, 1.000, 1.000, 1.000,&
         &3.632, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 0.000, 3.632,&
         &1.000, 0.000, 0.000, 0.000, 1.000, 1.000, 1.000, 1.000,&
         &3.632, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 0.000, 3.632,&
         &7.592, 9.800, 9.800, 9.800, 0.000, 0.000, 0.000, 0.000,&
         &18.632, 7.592, 0.000, 3.176, 3.176, 3.176, 3.176, 3.176,&
         &3.176,-0.136,-1.240,-1.240,-1.240, 3.176, 0.986, 3.176,&
         &0.986, 0.986, 9.800,18.632,&
         &7.592, 9.800, 9.800, 9.800, 0.000, 0.000, 0.000, 0.000,&
         &18.632, 7.592, 0.000, 3.176, 3.176, 3.176, 3.176, 3.176,&
         &3.176,-0.136,-1.240,-1.240,-1.240, 3.176, 0.986, 3.176,&
         &0.986, 0.986, 9.800,18.632,&
         &7.592, 9.800, 9.800, 9.800, 0.000, 0.000, 0.000, 0.000,&
         &18.632, 7.592, 0.000, 3.176, 3.176, 3.176, 3.176, 3.176,&
         &3.176,-0.136,-1.240,-1.240,-1.240, 3.176, 0.986, 3.176,&
         &0.986, 0.986, 9.800,18.632,&
         &7.592, 9.800, 9.800, 9.800, 0.000, 0.000, 0.000, 0.000,&
         &18.632, 7.592, 0.000, 3.176, 3.176, 3.176, 3.176, 3.176,&
         &3.176,-0.136,-1.240,-1.240,-1.240, 3.176, 0.986, 3.176,&
         &0.986, 0.986, 9.800,18.632,&
         &1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &0.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 1.000, 0.000,&
         &0.000,-3.200,-3.200,-3.200, 1.000, 1.000, 1.000, 1.000,&
         &5.632, 0.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000,-3.200, 5.632,&
         &7.592, 9.800, 9.800, 9.800, 0.000, 0.000, 0.000, 0.000,&
         &18.632, 7.592, 0.000, 3.176, 3.176, 3.176, 3.176, 3.176,&
         &3.176,-0.136,-1.240,-1.240,-1.240, 3.176, 0.986, 3.176,&
         &0.986, 0.986, 9.800,18.632,&
         &-1.408, 0.800, 0.800, 0.800, 1.000, 1.000, 1.000, 1.000,&
         &9.632,-1.408, 1.000, 0.000, 0.000, 0.000, 0.000, 0.000,&
         &0.000, 1.000, 1.000, 1.000, 1.000, 0.000, 1.000, 0.000,&
         &1.000, 1.000, 0.800, 9.632,&
         &-1.408, 0.800, 0.800, 0.800, 1.000, 1.000, 1.000, 1.000,&
         &9.632,-1.408, 1.000, 0.000, 0.000, 0.000, 0.000, 0.000,&
         &0.000, 1.000, 1.000, 1.000, 1.000, 0.000, 1.000, 0.000,&
         &1.000, 1.000, 0.800, 9.632,&
         &-1.408, 0.800, 0.800, 0.800, 1.000, 1.000, 1.000, 1.000,&
         &9.632,-1.408, 1.000, 0.000, 0.000, 0.000, 0.000, 0.000,&
         &0.000, 1.000, 1.000, 1.000, 1.000, 0.000, 1.000, 0.000,&
         &1.000, 1.000, 0.800, 9.632,&
         &-1.408, 0.800, 0.800, 0.800, 1.000, 1.000, 1.000, 1.000,&
         &9.632,-1.408, 1.000, 0.000, 0.000, 0.000, 0.000, 0.000,&
         &0.000, 1.000, 1.000, 1.000, 1.000, 0.000, 1.000, 0.000,&
         &1.000, 1.000, 0.800, 9.632,&
         &-1.408, 0.800, 0.800, 0.800, 1.000, 1.000, 1.000, 1.000,&
         &9.632,-1.408, 1.000, 0.000, 0.000, 0.000, 0.000, 0.000,&
         &0.000, 1.000, 1.000, 1.000, 1.000, 0.000, 1.000, 0.000,&
         &1.000, 1.000, 0.800, 9.632,&
         &-1.408, 0.800, 0.800, 0.800, 1.000, 1.000, 1.000, 1.000,&
         &9.632,-1.408, 1.000, 0.000, 0.000, 0.000, 0.000, 0.000,&
         &0.000, 1.000, 1.000, 1.000, 1.000, 0.000, 1.000, 0.000,&
         &1.000, 1.000, 0.800, 9.632,&
         &1.592, 3.800, 3.800, 3.800, 1.000, 1.000, 1.000, 1.000,&
         &12.632, 1.592, 1.000,-2.824,-2.824,-2.824,-2.824,-2.824,&
         &-2.824, 0.000, 1.000, 1.000, 1.000,-2.824,-5.032,-2.824,&
         &-5.032,-5.032, 3.800,12.632,&
         &2.592, 4.800, 4.800, 4.800, 1.000, 1.000, 1.000, 1.000,&
         &13.632, 2.592, 1.000,-1.824,-1.824,-1.824,-1.824,-1.824,&
         &-1.824,-5.136, 0.000, 0.000, 0.000,-1.824,-4.032,-1.824,&
         &-4.032,-4.032, 4.800,13.632,&
         &2.592, 4.800, 4.800, 4.800, 1.000, 1.000, 1.000, 1.000,&
         &13.632, 2.592, 1.000,-1.824,-1.824,-1.824,-1.824,-1.824,&
         &-1.824,-5.136, 0.000, 0.000, 0.000,-1.824,-4.032,-1.824,&
         &-4.032,-4.032, 4.800,13.632,&
         &2.592, 4.800, 4.800, 4.800, 1.000, 1.000, 1.000, 1.000,&
         &13.632, 2.592, 1.000,-1.824,-1.824,-1.824,-1.824,-1.824,&
         &-1.824,-5.136, 0.000, 0.000, 0.000,-1.824,-4.032,-1.824,&
         &-4.032,-4.032, 4.800,13.632,&
         &-1.408, 0.800, 0.800, 0.800, 1.000, 1.000, 1.000, 1.000,&
         &9.632,-1.408, 1.000, 0.000, 0.000, 0.000, 0.000, 0.000,&
         &0.000, 1.000, 1.000, 1.000, 1.000, 0.000, 1.000, 0.000,&
         &1.000, 1.000, 0.800, 9.632,&
         &0.592, 2.800, 2.800, 2.800, 1.000, 1.000, 1.000, 1.000,&
         &11.632, 0.592, 1.000,-3.824,-3.824,-3.824,-3.824,-3.824,&
         &-3.824, 1.000, 1.000, 1.000, 1.000,-3.824, 0.000,-3.824,&
         &0.000, 0.000, 2.800,11.632,&
         &-1.408, 0.800, 0.800, 0.800, 1.000, 1.000, 1.000, 1.000,&
         &9.632,-1.408, 1.000, 0.000, 0.000, 0.000, 0.000, 0.000,&
         &0.000, 1.000, 1.000, 1.000, 1.000, 0.000, 1.000, 0.000,&
         &1.000, 1.000, 0.800, 9.632,&
         &0.592, 2.800, 2.800, 2.800, 1.000, 1.000, 1.000, 1.000,&
         &11.632, 0.592, 1.000,-3.824,-3.824,-3.824,-3.824,-3.824,&
         &-3.824, 1.000, 1.000, 1.000, 1.000,-3.824, 0.000,-3.824,&
         &0.000, 0.000, 2.800,11.632,&
         &0.592, 2.800, 2.800, 2.800, 1.000, 1.000, 1.000, 1.000,&
         &11.632, 0.592, 1.000,-3.824,-3.824,-3.824,-3.824,-3.824,&
         &-3.824, 1.000, 1.000, 1.000, 1.000,-3.824, 0.000,-3.824,&
         &0.000, 0.000, 2.800,11.632,&
         &1.000, 0.000, 0.000, 0.000, 1.000, 1.000, 1.000, 1.000,&
         &3.632, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 0.000, 3.632,&
         &1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &0.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000, 1.000,&
         &1.000, 1.000, 1.000, 0.000/
    data IPOINT(1:MAXSP_TABLE)/1,2,3,4*4,5,6,7,8,4*9,2*10,8*11,12,3*13,3*14,&
         &2*15,5*16,17,5*18,3*19,5*20,21,5*22,4*23,3*24,2*25,&
         &2*26,27*27,11*28/

    ! Check whether debugging is enabled
    call DBCHK (DEBUG,'SITSET',6,ICYC)

    !  DEFAULT MERCH LIMITS ARE SET IN LS/VOLS

    !  IF SITE INDEX SPECIES IS NOT GIVEN, THEN ASSUME AN AVERAGE SITE
    !  INDEX OF 56 FOR SUGAR MAPLE.

    if (ISISP .le.0) ISISP = 27
    if (SITEAR(ISISP).le.0.0) SITEAR(ISISP) = 56.

    if (DEBUG) write(JOSTND,9003)ISISP,SITEAR(ISISP)
    9003 format('MAIN REF SPECIES ',I5,' SITE INDEX ',F10.1)

    do ISPC = 1,CFG_MAXSP
       JSITE = IPOINT(ISISP)
       JSPC = IPOINT(ISPC)
       if (SITEAR(ISPC).gt.0.0001) go to 25
       if (SICOEF(JSITE,JSPC).eq.0) then
          SITEAR(ISPC) = SITEAR(ISISP)
       else if (SICOEF(JSITE,JSPC).eq.1) then
          SITEAR(ISPC) = (SITEAR(ISISP)-SICOEF(JSPC,JSITE))/1.104
       else
          SITEAR(ISPC) = SICOEF(JSITE,JSPC)+1.104*SITEAR(ISISP)
       end if
       if (DEBUG) write(JOSTND,*)'SDIDEF= ',SDIDEF(ISPC),&
            &' JSPC= ',JSPC,' JSITE= ',JSITE
       25 continue
    end do

    !  HT-DBH COEFFICIENTS

    HT1(1) = 4.5084
    HT1(2) = 4.5084
    HT1(3) = 4.5084
    HT1(4) = 4.5084
    HT1(5) = 4.5084
    HT1(6) = 4.5084
    HT1(7) = 4.5084
    HT1(8) = 4.5084
    HT1(9) = 4.6090
    HT1(10) = 4.6897
    HT1(11) = 4.4718
    HT1(12) = 4.5084
    HT1(13) = 4.5084
    HT1(14) = 4.4718
    HT1(15) = 4.4718
    HT1(16) = 4.5084
    HT1(17) = 4.5084
    HT1(18) = 4.3898
    HT1(19) = 4.5084
    HT1(20) = 4.6271
    HT1(21) = 4.3898
    HT1(22) = 4.3898
    HT1(23) = 4.5457
    HT1(24) = 4.5457
    HT1(25) = 4.0374
    HT1(26) = 4.3379
    HT1(27) = 4.4834
    HT1(28) = 4.4834
    HT1(29) = 4.5991
    HT1(30) = 4.4388
    HT1(31) = 4.4522
    HT1(32) = 4.4388
    HT1(33) = 4.4388
    HT1(34) = 4.4388
    HT1(35) = 4.5128
    HT1(36) = 4.5128
    HT1(37) = 4.5128
    HT1(38) = 4.5128
    HT1(39) = 4.5128
    HT1(40) = 4.4772
    HT1(41) = 4.4819
    HT1(42) = 4.5959
    HT1(43) = 4.6155
    HT1(44) = 4.6155
    HT1(45) = 4.4819
    HT1(46) = 4.6892
    HT1(47) = 4.5920
    HT1(48) = 4.6067
    HT1(49) = 4.5128
    HT1(50) = 4.5959
    HT1(51) = 4.9396
    HT1(52) = 4.5959
    HT1(53) = 4.5959
    HT1(54) = 4.3286
    HT1(55) = 4.5463
    HT1(56) = 4.5225
    HT1(57) = 4.3420
    HT1(58) = 4.2496
    HT1(59) = 4.5225
    HT1(60) = 4.5225
    HT1(61) = 4.4618
    HT1(62) = 4.5577
    HT1(63) = 4.5225
    HT1(64) = 4.4618
    HT1(65) = 4.7342
    HT1(66) = 4.6135
    HT1(67) = 4.5202
    HT1(68) = 4.5142
    HT1(69) = 4.4747
    HT1(70) = 4.7342
    HT1(71) = 4.0322
    HT1(72) = 4.5820
    HT1(73) = 4.5820
    HT1(74) = 4.4388
    HT1(75) = 4.4207
    HT1(76) = 4.4207
    HT1(77) = 4.4207
    HT1(78) = 4.5018
    HT1(79) = 4.5018
    HT1(80) = 4.0322
    HT1(81) = 4.4004
    HT1(82) = 4.3609
    HT1(83) = 3.9678
    HT1(84) = 4.4330
    HT1(85) = 4.3802
    HT1(86) = 4.1352
    HT1(87) = 4.4207
    HT1(88) = 4.6355
    HT1(89) = 4.9396
    HT1(90) = 4.4299
    HT1(91) = 4.4911
    HT1(92) = 4.3383
    HT1(93) = 4.5820
    HT1(94) = 4.5820
    HT1(95) = 4.3744
    HT1(96) = 4.6008
    HT1(97) = 4.6238
    HT1(98) = 4.4207
    HT1(99) = 4.5018
    HT1(100) = 4.4207
    HT1(101) = 4.4207
    HT1(102) = 4.4207
    HT1(103) = 4.0322
    HT1(104) = 3.7301
    HT1(105) = 4.4207
    HT1(106) = 4.0322
    HT1(107) = 3.9678
    HT1(108) = 4.4207

    HT2(1) = -6.0116
    HT2(2) = -6.0116
    HT2(3) = -6.0116
    HT2(4) = -6.0116
    HT2(5) = -6.0116
    HT2(6) = -6.0116
    HT2(7) = -6.0116
    HT2(8) = -6.0116
    HT2(9) = -6.1896
    HT2(10) = -6.8801
    HT2(11) = -5.0078
    HT2(12) = -6.0116
    HT2(13) = -6.0116
    HT2(14) = -5.0078
    HT2(15) = -5.0078
    HT2(16) = -6.0116
    HT2(17) = -6.0116
    HT2(18) = -5.7183
    HT2(19) = -6.0116
    HT2(20) = -6.4095
    HT2(21) = -5.7183
    HT2(22) = -5.7183
    HT2(23) = -6.8000
    HT2(24) = -6.8000
    HT2(25) = -4.2964
    HT2(26) = -3.8214
    HT2(27) = -4.5431
    HT2(28) = -4.5431
    HT2(29) = -6.6706
    HT2(30) = -4.0872
    HT2(31) = -4.5758
    HT2(32) = -4.0872
    HT2(33) = -4.0872
    HT2(34) = -4.0872
    HT2(35) = -4.9918
    HT2(36) = -4.9918
    HT2(37) = -4.9918
    HT2(38) = -4.9918
    HT2(39) = -4.9918
    HT2(40) = -4.7206
    HT2(41) = -4.5314
    HT2(42) = -6.4497
    HT2(43) = -6.2945
    HT2(44) = -6.2945
    HT2(45) = -4.5314
    HT2(46) = -4.9605
    HT2(47) = -5.1719
    HT2(48) = -5.2030
    HT2(49) = -4.9918
    HT2(50) = -6.4497
    HT2(51) = -8.1838
    HT2(52) = -6.4497
    HT2(53) = -6.4497
    HT2(54) = -4.0922
    HT2(55) = -5.2287
    HT2(56) = -4.9401
    HT2(57) = -5.1193
    HT2(58) = -4.8061
    HT2(59) = -4.9401
    HT2(60) = -4.9401
    HT2(61) = -4.8786
    HT2(62) = -4.9595
    HT2(63) = -4.9401
    HT2(64) = -4.8786
    HT2(65) = -6.2674
    HT2(66) = -5.7613
    HT2(67) = -4.8896
    HT2(68) = -5.2205
    HT2(69) = -4.8698
    HT2(70) = -6.2674
    HT2(71) = -3.0833
    HT2(72) = -5.0903
    HT2(73) = -5.0903
    HT2(74) = -4.0872
    HT2(75) = -5.1435
    HT2(76) = -5.1435
    HT2(77) = -5.1435
    HT2(78) = -5.6123
    HT2(79) = -5.6123
    HT2(80) = -3.0833
    HT2(81) = -4.7519
    HT2(82) = -4.1423
    HT2(83) = -3.2510
    HT2(84) = -4.5383
    HT2(85) = -4.7903
    HT2(86) = -3.7450
    HT2(87) = -5.1435
    HT2(88) = -5.2776
    HT2(89) = -8.1838
    HT2(90) = -4.9920
    HT2(91) = -5.7928
    HT2(92) = -4.5018
    HT2(93) = -5.0903
    HT2(94) = -5.0903
    HT2(95) = -4.5257
    HT2(96) = -7.2732
    HT2(97) = -7.4847
    HT2(98) = -5.1435
    HT2(99) = -5.6123
    HT2(100) = -5.1435
    HT2(101) = -5.1435
    HT2(102) = -5.1435
    HT2(103) = -3.0833
    HT2(104) = -2.7758
    HT2(105) = -5.1435
    HT2(106) = -3.0833
    HT2(107) = -3.2510
    HT2(108) = -5.1435

    !  FOR ALLEGHENY SUBSTITUTE HT-DBH COEFFICIENTS FIT FROM TECH NOTE 6
    !  BY A.F.HOUGH

    if (IFOR.eq.3) then
       ! RED MAPLE
       HT1(26) = 4.6839
       HT2(26) = -4.9622
       ! SUGAR MAPLE
       HT1(27) = 4.6354
       HT2(27) = -4.7168
       ! YELLOW BIRCH
       HT1(30) = 4.4635
       HT2(30) = -3.6456
       ! SWEET BIRCH USE YELLOW BIRCH
       HT1(31) = 4.4635
       HT2(31) = -3.6456
       ! PAPER BIRCH USE YELLOW BIRCH
       HT1(33) = 4.4635
       HT2(33) = -3.6456
       ! AMERICAN BEECH
       HT1(40) = 4.5497
       HT2(40) = -4.6727
       ! ASH SP. USE WHITE ASH
       HT1(41) = 4.6804
       HT2(41) = -4.5561
       ! WHITE ASH
       HT1(42) = 4.6804
       HT2(42) = -4.5561
       ! GREEN ASH USE WHITE ASH
       HT1(44) = 4.6804
       HT2(44) = -4.5561
       ! BLACK CHERRY
       HT1(54) = 4.7614
       HT2(54) = -5.3776
       ! WHITE OAK
       HT1(55) = 4.9100
       HT2(55) = -7.2941
       ! SCARLET OAK
       HT1(60) = 4.9100
       HT2(60) = -7.2941
       ! CHESTNUT OAK
       HT1(64) = 4.9100
       HT2(64) = -7.2941
       ! N. RED OAK
       HT1(67) = 4.9100
       HT2(67) = -7.2941
       ! BLACK OAK
       HT1(69) = 4.9100
       HT2(69) = -7.2941
       ! OTHER HARDWOODS USE HOPHORNBEAM
       HT1(71) = 4.4393
       HT2(71) = -4.0711
       ! AMERICAN BASSWOOD
       HT1(93) = 4.6855
       HT2(93) = -4.8690
       ! SERVICEBERRY USE HOPHORNBEAM
       HT1(102) = 4.4393
       HT2(102) = -4.0711
       ! HOPHORNBEAM
       HT1(106) = 4.4393
       HT2(106) = -4.0711
       ! PIN CHERRY  USE BLACK CHERRY
       HT1(108) = 4.7614
       HT2(108) = -5.3776
    end if

    !  SET SDIDEF ARRAY, IF NOT SET BY KEYWORD.

    do I = 1,CFG_MAXSP
       if (SDIDEF(I) .le.0.) then
          if (BAMAX .gt.0.) then
             SDIDEF(I) = BAMAX/(0.5454154*(PMSDIU/100.))
          else
             SDIDEF(I) = SDICON(I)
          end if
       end if
       30 continue
    end do

    !  LOAD VOLUME DEFAULT MERCH. SPECS.

    do ISPC = 1,CFG_MAXSP
       if (DBHMIN(ISPC).le.0.) then !SET **TOPD** DEFAULT
          if (ISPC.le.25) then !SOFTWOODS
             DBHMIN(ISPC) = 5.
          else !HARDWOODS
             select case(IFOR)
             case(1,3)
                DBHMIN(ISPC) = 6.
             case(4)
                DBHMIN(ISPC) = 8.
             case(2,5)
                DBHMIN(ISPC) = 5.
             end select
          end if
       end if
       if (TOPD(ISPC).le.0.) then !SET **TOPD** DEFAULT
          if (ISPC.le.25) then !SOFTWOODS
             TOPD(ISPC) = 4.
          else
             select case(IFOR)
             case(3)
                TOPD(ISPC) = 5.
             case default
                TOPD(ISPC) = 4.
             end select
          end if
       end if
       if (BFMIND(ISPC).le.0.) then !SET **BFMIND** DEFAULT
          if (ISPC.le.25) then !SOFTWOODS
             BFMIND(ISPC) = 9.
          else !HARDWOODS
             BFMIND(ISPC) = 11.
          end if
       end if
       if (BFTOPD(ISPC).le.0.) then !SET **BFTOPD** DEFAULT
          if (ISPC.le.25) then !SOFTWOODS
             BFTOPD(ISPC) = 7.6
          else !HARDWOODS
             BFTOPD(ISPC) = 9.6
          end if
       end if
       if (SCFMIND(ISPC).le.0.) then !SET **SCFMIND** DEFAULT
          if (ISPC.le.25) then !SOFTWOODS
             SCFMIND(ISPC) = 9.
          else !HARDWOODS
             SCFMIND(ISPC) = 11.
          end if
       end if
       if (SCFTOPD(ISPC).le.0.) then !SET **SCFTOPD** DEFAULT
          if (ISPC.le.25) then !SOFTWOODS
             SCFTOPD(ISPC) = 7.6
          else !HARDWOODS
             SCFTOPD(ISPC) = 9.6
          end if
       end if
    end do

    !  LOAD VOLUME EQUATION ARRAYS FOR ALL SPECIES

    KFORST = KODFOR-900
    IREGN = 9
    write(FORST,'(I2)')KFORST
    if (KFORST.lt.10)FORST(1:1) = '0'
    DIST = '  '
    PROD = '  '
    VAR = 'NE'

    if (LFIANVB) call NVB_REGION_CHECK
    do ISPC = 1,CFG_MAXSP
       read(FIAJSP(ISPC),'(I4)')IFIASP
       VOLEQ = '           '
       if (((METHC(ISPC).eq.6).or.(METHC(ISPC).eq.9).or.&
            &(METHC(ISPC).eq.5)).and.(VEQNNC(ISPC).eq.'           ')) then
          if (METHC(ISPC).eq.5) then
             VOLEQ(1:7) = '900DVEE'
          else
             VOLEQ(1:7) = '900CLKE'
          end if
          PROD = '02'
          call VOLEQDEF(VAR,IREGN,FORST,DIST,IFIASP,PROD,VOLEQ,ERRFLAG)
          VEQNNC(ISPC) = VOLEQ
          !      WRITE(16,*)'PROD,IFIASP,ISPC,VEQNNC(ISPC)= ',PROD,IFIASP,ISPC,
          !     &VEQNNC(ISPC)
       else if (METHC(ISPC).eq.10) then
          call NVBEQDEF(IFIASP, VOLEQ)
          VEQNNC(ISPC) = VOLEQ
       end if
       if (VEQNNC(ISPC)(11:11) .eq. CHAR(0)) VEQNNC(ISPC)(11:11) = " "
       if (((METHB(ISPC).eq.6).or.(METHB(ISPC).eq.9).or.&
            &(METHB(ISPC).eq.5)).and.(VEQNNB(ISPC).eq.'           ')) then
          VOLEQ = '           '
          if (METHB(ISPC).eq.5) then
             if (KFORST.eq.19) then
                VOLEQ(1:7) = '903DVEE'
             else if ((KFORST.eq.11).or.(KFORST.eq.14)) then
                VOLEQ(1:7) = '902DVEE'
             else if ((KFORST.eq.20).or.(KFORST.eq.22).or.(KFORST.eq.30)) then
                VOLEQ(1:7) = '904DVEE'
             else if (KFORST.eq.21) then
                if (ISPC.le.25) then
                   VOLEQ(1:7) = '906DVEE'
                else
                   VOLEQ(1:7) = '905DVEE'
                end if
             end if
          else
             VOLEQ(1:7) = '900CLKE'
          end if
          PROD = '01'
          call VOLEQDEF(VAR,IREGN,FORST,DIST,IFIASP,PROD,VOLEQ,ERRFLAG)
          VEQNNB(ISPC) = VOLEQ
       end if
    end do

    do I = 1,15
       J = (I-1)*10 + 1
       JJ = J+9
       if (JJ.gt.CFG_MAXSP)JJ = CFG_MAXSP
       write(JOSTND,90)(NSP(K,1)(1:2),K = J,JJ)
       90 format(/'SPECIES ',5X,10(A2,6X))
       write(JOSTND,91)(NINT(SDIDEF(K)),K = J,JJ )
       91 format('SDI MAX ',   10I8.0)
       if (JJ .eq. CFG_MAXSP)go to 93
       92 continue
    end do
    93 continue

    !  IF FIA CODES WERE IN INPUT DATA, WRITE TRANSLATION TABLE

    if (LFIA) then
       call FIAHEAD(JOSTND)
       write(JOSTND,211) (NSP(I,1)(1:2),FIAJSP(I),I = 1,CFG_MAXSP)
       211 format ((T12,8(A3,'=',A6,:,'; '),A,'=',A6))
    end if

    !  WRITE VOLUME EQUATION NUMBER TABLE

    call VOLEQHEAD(JOSTND)
    write(JOSTND,230)(NSP(J,1)(1:2),VEQNNC(J),VEQNNB(J),J = 1,CFG_MAXSP)
    230 format(4(2X,A2,4X,A11,1X,A10,1X))

    return
  end subroutine SITSET_NE

end module SITSET_NE_MOD
