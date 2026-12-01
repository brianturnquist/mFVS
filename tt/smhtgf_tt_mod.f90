!=================!
!   tt : smhtgf   !
!=================!
! TT $Id$
! TT implementation of SMHTGF (MOD12 + SP10), renamed SMHTGF_TT. The TT
! BINDIMPL routine binds it to the dispatcher in dispatch/smhtgf_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module SMHTGF_TT_MOD
  implicit none
  private
  public :: SMHTGF_TT

contains

  subroutine SMHTGF_TT(ISPC,I,HTGRTH,CR,TPCCF,LESTB,DEBUG)
    use BACHLO_MOD, only: BACHLO
    use RANN_MOD, only: RANN
    use FINDAG_MOD, only: FINDAG
    implicit none

    ! THIS SUBROUTINE COMPUTES THE HEIGHT GROWTH FOR SMALL TREES (HTGRTH)
    ! IN REAL SCALE.
    ! CALLED FROM **REGENT.
    ! CALLS **FINDAG

    ! Common blocks
    include 'PRGPRM.f90'
    include 'ARRAYS.f90'
    include 'PLOT.f90'
    include 'CALCOM.f90'
    include 'COEFFS.f90'
    include 'CONTRL.f90'
    include 'OUTCOM.f90'
    include 'PDEN.f90'
    include 'VARCOM.f90'

    ! Variables
    logical :: DEBUG,LESTB
    integer :: I,ISPC
    real    :: D1,D2,H,SITAGE,SITHT,AGMAX,HTMAX,HTMAX2
    real    :: TPCCF,CR,HTGRTH,D,BETA1,BETA2,HTG1,STDDEV,HITE1
    real    :: HITE2,AG2,HTGR

    ! SPECIES ORDER FOR TETONS VARIANT:

    !  1=WB,  2=LM,  3=DF,  4=PM,  5=BS,  6=AS,  7=LP,  8=ES,  9=AF, 10=PP,
    ! 11=UJ, 12=RM, 13=BI, 14=MM, 15=NC, 16=MC, 17=OS, 18=OH

    ! VARIANT EXPANSION:
    ! BS USES ES EQUATIONS FROM TT
    ! PM USES PI (COMMON PINYON) EQUATIONS FROM UT
    ! PP USES PP EQUATIONS FROM CI
    ! UJ AND RM USE WJ (WESTERN JUNIPER) EQUATIONS FROM UT
    ! BI USES BM (BIGLEAF MAPLE) EQUATIONS FROM SO
    ! MM USES MM EQUATIONS FROM IE
    ! NC AND OH USE NC (NARROWLEAF COTTONWOOD) EQUATIONS FROM CR
    ! MC USES MC (CURL-LEAF MTN-MAHOGANY) EQUATIONS FROM SO
    ! OS USES OT (OTHER SP.) EQUATIONS FROM TT

    !  RESET ZRAND IF THIS IS THE START OF THE PROJECTION, THIS IS THE FIRST
    !  PREDICTION FOR A NEW TRIPLE, OR IF GROWTH IN THE PREVIOUS CYCLE WAS
    !  LESS THAN 0.1 FT.

    if (ZRAND(I).ne.-999.) go to 20
    10 continue
    ZRAND(I) = BACHLO(0.0,1.0,RANN)
    if (ZRAND(I).lt.-2.0.or. ZRAND(I).gt.2.0) go to 10
    20 continue

    D = DBH(I)
    if (D.le.0.0) then
       HTGRTH = 0.0
       go to 900
    end if

    select case (ISPC)

       ! QUAKING ASPEN

    case(6)
       SITAGE = 0.0
       SITHT = 0.0
       AGMAX = 0.0
       HTMAX = 0.0
       HTMAX2 = 0.0
       D1 = DBH(I)
       H = HT(I)
       D2 = 0.0
       if (DEBUG)write(JOSTND,*)' IN HTGF, CALLING FINDAG I= ',I
       call FINDAG(I,ISPC,D1,D2,H,SITAGE,SITHT,AGMAX,HTMAX,HTMAX2,&
            &DEBUG)

       !  COMPUTE HT GROWTH AND AGE FOR ASPEN.  EQUATION FORMULATED BY
       !  WAYNE SHEPPERD, ROCKY MNT FOREST EXP STN, FORT COLLINS, CO.

       if (LESTB) then
          SITAGE = ABIRTH(I)
       end if
       HITE1 = 26.9825*SITAGE**1.1752
       AG2 = SITAGE + 5.
       HITE2 = 26.9825*AG2**1.1752
       HTGR = (HITE2-HITE1)/(2.54*12.0)
       HTGRTH = HTGR+ZRAND(I)*.1

       ! GROWTH RATES APPEAR HIGH, REDUCE BY 25 PERCENT. DIXON 8-27-92.

       HTGRTH = HTGRTH * .75

       ! ALL OTHER TT SPECIES

    case default
       BETA1 = EXP(B0ACCF(ISPC) + B1ACCF(ISPC)*ALOG(TPCCF))
       BETA2 = EXP(B0BCCF(ISPC) + B1BCCF(ISPC)*ALOG(TPCCF))
       HTG1 = BETA1 + BETA2*CR
       STDDEV = HTG1*(B0ASTD(ISPC) + B1BSTD(ISPC)*CR)
       HTGRTH = HTG1 + ZRAND(I)*STDDEV

    end select

    !  IF ESTIMATED HEIGHT INCREMENT IS CLOSE TO ZERO, SET FLAG TO DRAW
    !  A NEW RANDOM ERROR ON NEXT PASS THROUGH.

    if (HTGRTH .gt.0.1) goto 900
    HTGRTH = 0.1
    ZRAND(I) = -999.
    900 continue

    if (DEBUG)write(JOSTND,*)' SMHTGF-I,ISPC,HTGRTH,D,ZRAND=',&
         &I,ISPC,HTGRTH,D,ZRAND(I)

    return
  end subroutine SMHTGF_TT

end module SMHTGF_TT_MOD
