!=================!
!   so : scomrt   !
!=================!
! SO $Id$
! Checked home of SCOMRT (MOD12f). Internal callers import it from this
! module, so the compiler checks their arguments; so/scomrt.f90 keeps the
! legacy external procedure.
module SCOMRT_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_SO
  implicit none
  private
  public :: SCOMRT

contains

  subroutine SCOMRT(TOKILL,DEBUG,SUMKIL)
    use MORTALLOC_MOD, only: MORTALLOC
    implicit none

    ! SUBROUTINE TO DISTRIBUTE MORTALITY ACCORDING TO PERCENTILE AND
    ! SPECIES TOLERANCE.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'ARRAYS.f90'
    include 'CONTRL.f90'
    include 'OUTCOM.f90'
    include 'PLOT.f90'
    include 'COEFFS.f90'
    include 'ESTREE.f90'
    include 'MULTCM.f90'
    include 'PDEN.f90'

    ! Variables
    real    :: VARADJ(MAXSP),TEMWK2(MAXTRE),EFFTR(MAXTRE)
    real    :: SUMKIL,TOKILL,PEFF
    integer :: I,JPASS
    integer :: JSPC,IG
    real    :: TEMKIL,PASS1
    logical :: DEBUG

    !  SPECIES ORDER:
    !  1=WP,  2=SP,  3=DF,  4=WF,  5=MH,  6=IC,  7=LP,  8=ES,  9=SH,  10=PP,
    ! 11=JU, 12=GF, 13=AF, 14=SF, 15=NF, 16=WB, 17=WL, 18=RC, 19=WH,  20=PY,
    ! 21=WA, 22=RA, 23=BM, 24=AS, 25=CW, 26=CH, 27=WO, 28=WI, 29=GC,  30=MC,
    ! 31=MB, 32=OS, 33=OH

    data VARADJ(1:MAXSP_TABLE)/&
         &0.7,  0.75,  0.7,  0.55,  0.5,  0.65,  0.9,  0.6,  0.6,  0.85,&
         &1.1,  0.55, 0.55,   0.5,  0.7,   0.8,   1.,  0.5,  0.5,   0.5,&
         &1.,   0.9,  0.7,   1.3, 0.85,   1.1,   1.,  1.3,  0.8,   1.1,&
         &1.1,   0.7,   1./

    ! ADJUST = FINAL SCALAR ADJUSTMENT NEEDED TO SCALE MORTALITY VALUES
    !          TO ACHIEVE THE DESIRED MORTALITY LEVEL
    !  SHORT = TPA SHORT OF REACHING THE DESIRED MORTALITY LEVEL (DUE TO
    !          ALL THE TREE'S PROB BEING ATTRIBUTED TO MORTALITY BEFORE THE
    !          DESIRED STAND LEVEL MORTALITY LEVEL IS REACHED)
    ! TOKILL = NUMBER OF TREES TO KILL THIS CYCLE
    ! SUMKIL = RUNNING TOTAL OF NUMBER OF TREES KILLED SO FAR
    !  PASS1 = NUMBER OF TREES KILLED IN ONE PASS THROUGH THE TREELIST
    !          WITH THE SPECIFIED TREE LEVEL MORTALITY EFFICIENCIES
    ! VARADJ = TREE SHADE TOLERANCE (1.0 = MOST INTOLERANT)
    !  JPASS = VARIABLE TO TRACK THE NUMBER OF PASSES THROUGH THE LOGIC
    ! TPALFT = DIFFERENCE BETWEEN INITIAL TPA AND MORTALITY TPA

    if (DEBUG)write(JOSTND,20)ICYC,TOKILL
    20 format('0ENTERING VARMRT CYCLE =',I3,' DENSITY RELATED TOKILL = ',&
         &F6.1)

    ! DETERMINE TOTAL NUMBER OF TREES TO KILL IF BACKGROUND MORTALITY
    ! IS STILL IN EFFECT.

    if (TOKILL .eq.0.0) then
       do I = 1,ITRN
          TOKILL = TOKILL+WK2(I)
       end do
       if (DEBUG)write(JOSTND,*)' BACKGROUND TOKILL = ',TOKILL
    end if

    ! INITIALIZE SCALARS AND ARRAYS.

    TEMKIL = TOKILL
    JPASS = 0
    PASS1 = 0.
    SUMKIL = 0.
    do I = 1,ITRN
       WK2(I) = 0.
       TEMWK2(I) = 0.
       EFFTR(I) = 0.
    end do

    ! PASS THROUGH THE TREELIST AND LOAD MORTALITY EFFICIENCY VALUES FOR
    ! EACH TREE RECORD.
    ! CALCULATE HOW MANY TPA WILL BE KILLED IN ONE PASS THROUGH THE TREELIST
    ! WITH EFFICIENCY VALUES SET AT THIS LEVEL.

    do I = 1,ITRN
       JSPC = ISP(I)
       PEFF = 0.84525 - 0.01074*PCT(I) + 0.0000002*PCT(I)**3.0
       if (PEFF .gt.1.0) PEFF = 1.0
       if (PEFF .lt.0.01) PEFF = 0.01
       EFFTR(I) = PEFF * VARADJ(JSPC) * 0.01
       PASS1 = PASS1 + PROB(I)*EFFTR(I)
    end do
    if (DEBUG)write(JOSTND,30)ITRN,(EFFTR(IG),IG = 1,ITRN)
    30 format(' MORTALITY EFFICIENCY VALUES, ITRN = ',I7,&
         &(/10F10.5))
    if (DEBUG)write(JOSTND,*)' TREES KILLED IN ONE PASS = ',PASS1

    !  CALCULATE THE APPROXIMATE NUMBER OF PASSES NEEDED TO ACHIEVE THE
    !  DESIRED MORTALITY.

    call MORTALLOC(TOKILL,DEBUG,SUMKIL,PASS1,TEMKIL,JPASS,EFFTR,TEMWK2)

    return
  end subroutine SCOMRT

end module SCOMRT_MOD
