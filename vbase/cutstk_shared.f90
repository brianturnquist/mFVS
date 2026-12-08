!==================================!
!   Stocking levels for thinning   !
!==================================!
! Shared class stocking for all variants except NE. The full-stocking
! equations use eastern stocking categories, a basal-area weighted SDI,
! or the Colorado SDI defaults by model type.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: 5d725206 (MRG04p).
!   CUTSTK_CS  cs/cutstk.f  CS
!   CUTSTK_LS  ls/cutstk.f  LS
!   CUTSTK_ON  canada/on/cutstk.f  ON
!   CUTSTK_CR  cr/cutstk.f  CR
!   CUTSTK_IE  ie/cutstk.f  AK, BC, BM, CA, CI, EC, EM, IE, KT, NC, OC, OP, PN, SN, SO, TT, UT, WC, WS
module CUTSTK_SHARED_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_CS, MAXSP_ON
  implicit none
  private
  public :: AUTSTK_SHARED, CLSSTK_SHARED

  integer, parameter :: NCAT = 6  ! stocking categories

  ! CS stocking categories
  !  1 - SHORTLEAF PINE
  !  2 - EASTERN WHITE PINE
  !  3 - OAKS
  !  4 - NORTHERN HARDWOOD
  !  5 - NORTHERN HARDWOODS  50-100% BASSWOOD
  !  6 - NOT USED
  integer :: JJSP_CS(MAXSP_CS)
  real    :: A1_CS(NCAT),A2_CS(NCAT),A3_CS(NCAT)
  data JJSP_CS/5*1,2*2,2*3,18*4,3,3*4,3,8*4,3,5,4*4,21*3,10*4,19*3/
  data A1_CS/-.5779,-.5373,-.3430,-.1433,-.1879,0./
  data A2_CS/16.9246,23.1713,10.7172,7.1389,9.0272,0./
  data A3_CS/45.7353,60.8299,43.0417,34.3018,46.7800,0./

  ! LS and ON stocking categories
  !  1 - NORTHERN HARDWOODS
  !  2 - UPLAND AND RED OAK
  !  3 - ASPEN AND PAPER BIRCH
  !  4 - JACK PINE
  !  5 - WHITE AND BLACK SPRUCE
  !  6 - RED AND WHITE PINE
  integer :: JJSP_LS(MAXSP_ON)
  real    :: A1_LS(NCAT),A2_LS(NCAT),A3_LS(NCAT)
  data JJSP_LS/2*4,3*6,6*5,1,2*6,2*1,3,12*1,7*2,3*1,4*3,5*2,20*3,&
       &4,6,2*5/
  data A1_LS/-.1433,-.3430,-.5453,-.0935,-.2996,-.1869/
  data A2_LS/7.1389,10.7172,16.222,5.6206,14.5479,10.5087/
  data A3_LS/34.3018,43.0417,46.0012,80.2369,75.4377,103.2119/

contains

  subroutine AUTSTK_SHARED (FSTOCK)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    real    :: FSTOCK

    select case (CFG_VARIANTCD)
    case ('CS')
      call NORMAL_STOCKING(JJSP_CS,A1_CS,A2_CS,A3_CS,FSTOCK)
    case ('LS','ON')
      call NORMAL_STOCKING(JJSP_LS,A1_LS,A2_LS,A3_LS,FSTOCK)
    case ('CR')
      call COLORADO_STOCKING(FSTOCK)
    case ('AK','BC','BM','CA','CI','EC','EM','IE','KT','NC','OC','OP','PN','SN','SO','TT','UT','WC','WS')
      call WEIGHTED_SDI_STOCKING(FSTOCK)
    case default
      call DISPATCH_UNBOUND('AUTSTK_SHARED')
    end select
  end subroutine AUTSTK_SHARED

  subroutine NORMAL_STOCKING (JJSP,A1,A2,A3,FSTOCK)
    use ARRAYS_MOD, only: DBH, ISP, PROB
    use PLOT_MOD, only: RMSQD
    use CONTRL_MOD, only: ITRN
    implicit none

    ! Variables
    integer, intent(in) :: JJSP(:)
    real, intent(in) :: A1(NCAT),A2(NCAT),A3(NCAT)
    real    :: BASP(NCAT),TPRED(NCAT)
    real    :: FSTOCK,TOTBA,STTPA
    integer :: I,IISPG

    !  AUTSTK CALCULATES NORMAL STOCKING FOR AUTOMATIC THINS.

    !  VARIABLE DEFINITIONS:
    !  A1,A2,A3  COEFFICIENTS TO PREDICT TPA BY STOCKING CATEGORY
    !  TPRED     TREES PER ACRE FOR THE STAND AT 100% STOCKING-
    !            BY STOCKING CATEGORY.
    !  STTPA     NUMBER OF TREES PER ACRE PREDICTED FOR THE NEW STAND AT
    !            100% STOCKING--INCLUDES ALL SIX STOCKING CATEGORIES

    do I = 1,NCAT
       BASP(I) = 0.0
       TPRED(I) = 0.0
       10 continue
    end do
    TOTBA = 0.0

    !  DETERMINE TOTAL NUMBER OF TREES PER ACRE IN EACH SPECIES GROUP

    do I = 1,ITRN
       IISPG = JJSP(ISP(I))
       BASP(IISPG) = BASP(IISPG) + .0054542*DBH(I)*DBH(I)*PROB(I)
       20 continue
    end do

    !  RECALCULATE STOCKING PERCENT FOR LIVE TREES ONLY (ISTATUS = 1).

    do I = 1,NCAT
       if (BASP(I) .eq.0.0) then
          TPRED(I) = 1.0
          go to 30
       end if
       TOTBA = BASP(I)+TOTBA

       !  CALCULATE PREDICTED TREES PER ACRE FOR EACH SPECIES GROUP

       TPRED(I) = (A1(I)*RMSQD*RMSQD+A2(I)*RMSQD+A3(I))/&
            &(.0054542*RMSQD*RMSQD)
       30 continue
    end do

    !  WEIGHT PREDICTED TPA FOR EACH STOCKING CATEGORY BY PERCENT BA IN
    !  EACH STOCKING CATEGORY

    STTPA = (BASP(1)*TPRED(1)+BASP(2)*TPRED(2)+BASP(3)*TPRED(3)&
         &+BASP(4)*TPRED(4)+BASP(5)*TPRED(5)+&
         &BASP(6)*TPRED(6))/TOTBA
    FSTOCK = STTPA
    return
  end subroutine NORMAL_STOCKING

  subroutine WEIGHTED_SDI_STOCKING (FSTOCK)
    use ARRAYS_MOD, only: DBH, ISP, PROB
    use PLOT_MOD, only: RMSQD, SDIDEF
    use CONTRL_MOD, only: ITRN
    implicit none

    !  CALCULATES STOCKING LEVELS FOR VARIOUS THINNING OPTIONS.

    integer :: I,ISPC
    real    :: FSTOCK,TOTBA,TEMBA,TBA,TMPMAX

    !  AUTSTK CALCULATES NORMAL STOCKING FOR AUTOMATIC THINS.

    !  CALCULATE MAXIMUM SDI WEIGHTED BY BASAL AREA
    !  NOTE: 10.0 ** -1.605 = 0.02483133

    TOTBA = 0.0
    TEMBA = 0.0

    do I = 1,ITRN
       ISPC = ISP(I)
       TBA = 0.0054542 * DBH(I) * DBH(I) * PROB(I)
       TEMBA = TEMBA + TBA * SDIDEF(ISPC)
       TOTBA = TOTBA + TBA
       210 continue
    end do

    if (TOTBA.le.1..or. TEMBA.le.1) then
       FSTOCK = 0.
       go to 50
    else
       TMPMAX = TEMBA / TOTBA
    end if

    FSTOCK = 1./((0.02483133/TMPMAX) * 2.0**1.605)
    if (RMSQD.gt.2.0)&
         &FSTOCK = 1./((0.02483133/TMPMAX) *  RMSQD**1.605)
    50 continue
    return
  end subroutine WEIGHTED_SDI_STOCKING

  subroutine COLORADO_STOCKING (FSTOCK)
    use VARCFG_MOD, only: CFG_MAXSP
    use PLOT_MOD, only: IMODTY, RMSQD, SDIDEF
    implicit none

    !  CALCULATES STOCKING LEVELS FOR VARIOUS THINNING OPTIONS.

    integer :: I
    real    :: FSTOCK,SLP,TMPMAX,TEMP

    !  AUTSTK CALCULATES NORMAL STOCKING FOR AUTOMATIC THINS.

    !  USES EDMINSTERS SDI MAXIMUMS. IF USER SPECIFIED MAX
    !  IS PRESENT USE IT (1ST ONE IN SDIDEF ARRAY).  LIMIT FULSTK CALC
    !  TO QMD GE 2.0 INCHES FOR REASONABLE MAXIMUMS (APPROX 6000 TPA).

    !  SET EXPONENT BY MODEL TYPE.

    SLP = 1.70008
    if (IMODTY.eq.2.or. IMODTY.eq.3) then
       SLP = 1.65992
    else if (IMODTY.eq.4) then
       SLP = 1.66143
    else if (IMODTY.eq.5) then
       SLP = 1.68265
    end if

    !  SET SDI MAXIMUM BY USER ENTERED SDI, OR MODEL TYPE DEFAULT

    do I = 1,CFG_MAXSP
       if (SDIDEF(I) .eq.0.0) go to 210
       TMPMAX = SDIDEF(I)
       go to 220
       210 continue
    end do
    TMPMAX = 473.
    if (IMODTY.eq.2.or. IMODTY.eq.3) then
       TMPMAX = 408.
    else if (IMODTY.eq.4) then
       TMPMAX = 625.
    else if (IMODTY.eq.5) then
       TMPMAX = 573.
    end if
    220 continue

    !  CALCULATE FULL STOCKING

    TEMP = 10.0 ** (-SLP)

    FSTOCK = 1./((TEMP/TMPMAX) * 2.0**SLP)
    if (RMSQD.gt.2.0)&
         &FSTOCK = 1./((TEMP/TMPMAX) *  RMSQD**SLP)
    return
  end subroutine COLORADO_STOCKING

  subroutine CLSSTK_SHARED (CSTOCK,JTYP,JSPCUT,DL,DU,HL,HU,JPNUM)
    use ARRAYS_MOD, only: DBH, HT, ISP, ITRE, WK4
    use PLOT_MOD, only: NONSTK, PI
    use CONTRL_MOD, only: LEAVESP, ITRN, ISPGRP
    implicit none

    !  CLSSTK COMPUTES BA OR TPA STOCKING IN A SPECIFIED
    !  DBH/HT/SPECIES CLASS.

    !  CSTOCK = CLASS STOCKING
    !  JTYP   = 1 IF STOCKING IS IN TPA,  2 IF STOCKING IS IN BA
    !  JSPCUT = SPECIES WHICH WILL BE CUT
    !  LINCL  = LOGICAL VARIABLE USED TO INCLUDE SPECIES OR NOT.
    !  DL,DU  = LOWER AND UPPER DIAMETER LIMITS RESPECTIVELY (GE,LT)
    !  HL,HU  = LOWER AND UPPER HEIGHT LIMITS RESPECTIVELY (GE,LT)
    !  JPNUM = POINT NUMBER (IN FVS SEQUENCE FORMAT), 0 = ALL POINTS

    ! Variables
    logical :: LINCL
    real    :: CSTOCK,DL,DU,HL,HU,D,H,TPA
    integer :: JPNUM,JSPCUT,JTYP,IC,IGRP,IULIM,IG

    CSTOCK = 0.0
    do IC = 1,ITRN
       if (JPNUM.gt.0.and. ITRE(IC).ne.JPNUM)go to 100

       LINCL = .false.
       if ((JSPCUT.eq.0.or. JSPCUT.eq.ISP(IC)).and.&
            &.not.LEAVESP(ISP(IC))) then
          LINCL = .true.
       else if (JSPCUT.lt.0) then
          IGRP = -JSPCUT
          IULIM = ISPGRP(IGRP,1)+1
          do IG = 2,IULIM
             if ((ISP(IC) .eq. ISPGRP(IGRP,IG)).and..not.LEAVESP(ISP(IC))) then
                LINCL = .true.
                go to 61
             end if
             60 continue
          end do
       end if
       61 continue

       if (LINCL) then
          D = DBH(IC)
          H = HT(IC)
          TPA = WK4(IC)
          if (JPNUM.gt.0)TPA = TPA*(PI-FLOAT(NONSTK))
          if (D.lt.DL .or. D.ge.DU) go to 100
          if (H.lt.HL .or. H.ge.HU) go to 100
          if (JTYP.eq.1) then
             CSTOCK = CSTOCK + TPA
          else
             CSTOCK = CSTOCK + TPA*(D*D*0.005454154)
          end if
       end if
       100 continue
    end do
    return
  end subroutine CLSSTK_SHARED

end module CUTSTK_SHARED_MOD
