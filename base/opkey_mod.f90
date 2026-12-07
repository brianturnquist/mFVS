!==========================================!
!   Translate activity codes to keywords   !
!==========================================!
! BASE $Id$
module OPKEY_MOD
  use VARCFG_MOD, only: CFG_LMETRICVAR
  implicit none
  private
  public :: OPKEY

  integer, parameter, public :: NTRSLT = 148
  integer, protected, public :: ITRSL1(NTRSLT),ITRSL2(NTRSLT)
  ! Activity codes that only the metric variants use.
  integer, parameter, public :: METRIC_ACTIVITIES(4) = [100, 205, 490, 2010]

  !     ITRSL1= TRANSLATION TABLE, PART ONE. CONTAINS AN ORDERED LIST
  !             OF VALID ACTIVITY CODES.
  !     ITRSL2= TRANSLATION TABLE, PART TWO. CONTAINS A SUBSCRIPT TO
  !             THE POSITION IN THE KEYWORD TABLES THAT CONTAINS THE
  !             KEYWORD CORRESPONDING TO THE ACTIVITY.
  !             IF THE SUBSCRIPT IS UNDER 200, THEN THE KEYWORD IS
  !             PART OF THE BASE AND FOUND IN 'TABLE'.  IF IT IS OVER
  !             199, THEN THE KEYWORD IS FROM AS EXTENSION AND NUMBERED
  !             AS FOLLOWS:
  !                     200-299  ESTAB
  !                     300-399  DFTM
  !                     400-499  MPB
  !                     500-599  COVER
  !                     600-699  DBS  (DATABASE KEYWORDS)
  !                     700-799  CLIMATE-FVS
  !                     800-899  ** free spot **
  !                     900-999  BRUST
  !                    1000-1099 MIST
  !                    1100-1199 WSBWE (GenDefol)
  !                    1200-1299 DFB
  !                    1300-1399 WPBM--STAND LEVEL ACTIVITIES.
  !                    1400-1499 WRD VER. 3.0
  !                    1500-1599 FIRE
  !                    1600-1699 ECON

  !     NTRSLT= THE LENGTH OF THE TRANSLATION TABLES.

  data ITRSL1/ &
       &   33,   80,   81,   82,   90,   91,   92,   93,   94,   95, &
       &   96,   97,   98,   99,  100,  101,  102,  110,  111,  120, &
       &  198,  199,  200,  201,  202,  203,  204,  205,  206,  215, &
       &  216,  222,  223,  224,  225,  226,  227,  228,  229,  230, &
       &  231,  232,  233,  234,  235,  236,  237,  248,  249,  250, &
       &  260,  427,  428,  429,  430,  431,  432,  440,  442,  443, &
       &  444,  445,  450,  490,  491,  492,  493,  555,  810,  811, &
       &  900, 1001, 1002, 1003, 1004, 1005, 1006, 1007, 1008, 1009, &
       & 2001, 2002, 2003, 2004, 2005, 2006, 2007, 2008, 2009, 2010, 2150, &
       & 2151, 2152, 2153, 2154, 2155, 2156, 2157, 2158, 2159, 2160, &
       & 2208, 2209, 2210, 2320, 2401, 2402, 2403, 2414, 2415, 2416, &
       & 2417, 2430, 2431, 2432, 2433, 2501, 2505, 2506, 2507, 2512, &
       & 2520, 2521, 2522, 2523, 2525, 2529, 2530, 2538, 2539, 2548, &
       & 2549, 2550, 2553, 2554, 2605, 2606, 2607, 2608, 2609, 2701, &
       & 2702, 2703, 2704, 2801, 2802, 2803, 2804/

  data ITRSL2/ &
       &   33,   17,   96,  102,    3,   58,   62,   70,   59,  207, &
       &   45,   88,  110,  111,  118,  616,  603,   38,   37,  138, &
       &  135,   92,   48,   49,   71,  103,  107,  120,  144,   41, &
       &   42,   23,   24,   25,   26,   27,   28,   29,   30,  112, &
       &  115,   35,  122,  124,  129,  136,  141,  128,  108,   78, &
       &   34,  216,  211,  212,  202,  203,  229,  213,  215,   93, &
       &  145,  146,  226,  203,  204,  230,  205,  406,  306,  336, &
       &  512,  901,  902,  903,  904,  905,  906,  910,  911,  916, &
       & 1001, 1004, 1005, 1002, 1007, 1010, 1011, 1023, 1024, 1030, 1114, &
       & 1108, 1114, 1109, 1116, 1114, 1114, 1124, 1114, 1124, 1114, &
       & 1208, 1209, 1210, 1320, 1401, 1402, 1403, 1414, 1415, 1416, &
       & 1417, 1430, 1431, 1432, 1433, 1501, 1505, 1506, 1507, 1512, &
       & 1520, 1521, 1522, 1523, 1525, 1533, 1534, 1538, 1539, 1548, &
       & 1549, 1550, 1553, 1554, 1601, 1602, 1603, 1604, 1605, 1301, &
       & 1302, 1303, 1304,  703,  704,  705,  706/

contains

  subroutine OPKEY(IKEY)
    use OPBISR_MOD, only: OPBISR
    implicit none
    integer :: IKEY,IKEY2

    !     OPKEY RETURNS THE KEYWORD TABLE INDEX FOR ACTIVITY CODE IKEY,
    !     OR 0 IF IKEY IS NOT A KNOWN ACTIVITY CODE.

    call OPBISR (NTRSLT,ITRSL1,IKEY,IKEY2)
    if (.not.CFG_LMETRICVAR .and. any(METRIC_ACTIVITIES.eq.IKEY)) IKEY2 = 0
    IKEY = 0
    if (IKEY2.gt.0) IKEY = ITRSL2(IKEY2)
    return
  end subroutine OPKEY

end module OPKEY_MOD
