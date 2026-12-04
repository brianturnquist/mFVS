!===============================================!
!   Compute regeneration stocking probability   !
!===============================================!
! ESTB $Id$
! CI, EM, IE, KT implementation of ESTOCK (SP09 + MOD14), renamed ESTOCK_ESTB.
! Each of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/estock_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module ESTOCK_ESTB_MOD
  implicit none
  private
  public :: ESTOCK_ESTB

contains

  subroutine ESTOCK_ESTB (ELEV,IFO,XBAA,XBAALN,PN)
    use ESCOMN_MOD, only: IHAB, IPREP, BWB4, ELEVSQ, SLO, SQBWAF, SQREGT, TIME, XCOSAS, XSINAS
    implicit none

    !     CALCULATES PROBABILITY OF STOCKING FOR REGENERATION MODEL.
    !     COEFFICIENTS FOR PLANTING ARE NOT INCLUDED IN EQUATIONS.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    real    :: SHAB(16),SPRE(3,4),FORDF(20),FORGF(20),SSER(5)
    real    :: PN,XBAALN,XBAA,ELEV,SQSLO,SQSQ
    integer :: IFO,IEQ

    data SHAB/1.14975,0.070196,-.115832,0.0,.539949,-.060377,&
         &0.0, -.178929,  0.0, 0.356001, .278596,.181755,0.0,&
         &-0.764070, 0.403826, -0.837748/,&
         &SSER/0.0, 0.5976365, 1.3547862, 1.5073566, 1.1695859/

    !     COEFFICIENTS FOR SITE PREP BY HABITAT TYPE SERIES
    !     SITE PREP--> NONE     MECH     BURN

    data SPRE/  0.0,  -0.180267,  -0.485674,&
         &0.0,  -0.161450,  -0.189325,&
         &0.0,  -0.185464,  -0.346349,&
         &0.0,   0.068146,  -0.342800/
    data FORDF/2*0.0,1.077081, 5*0.0, 4*.730596, 3*0.0,1.077081,&
         &2*0.0,.286133,.805539/,  FORGF/4*0.0, -.482030,11*0.0,&
         &-.415825, 0.0,2*-1.087558/
    IEQ = 1
    if (IHAB.gt.4.and.IHAB.lt.9) IEQ = 2
    if (IHAB.eq.9.or.IHAB.eq.10) IEQ = 3
    if (IHAB.gt.10) IEQ = 4
    if (IPREP.gt.3) go to 100
    SQSLO = SQRT(SLO)
    SQSQ = SQSLO*SQRT(TIME)
    go to (20,40,60,80),IEQ
    20 continue

    !     P(STOCKING) DOUGLAS-FIR SERIES

    PN = -0.829879 +SHAB(IHAB) +.074061*XCOSAS*SQSQ&
         &-.067207*XSINAS*SQSQ -.021187*SQSQ&
         &+SPRE(IPREP,1) -.027058*ELEV +.213680*SQREGT&
         &+.129135*SQBWAF +FORDF(IFO)
    go to 200
    40 continue

    !     P(STOCKING) GRAND FIR SERIES.

    PN = -2.444807 +.392834*XCOSAS*SQSQ +SHAB(IHAB)&
         &+.117465*XSINAS*SQSQ -.316824*SQSQ&
         &+SPRE(IPREP,2) +FORGF(IFO) +.013726*XBAA&
         &-.0000822*XBAA*XBAA +.076197*ELEV -.000839*ELEVSQ&
         &+.555074*SQRT(TIME) -.013542*XCOSAS*SLO*XBAA&
         &-.013486*XSINAS*SLO*XBAA
    go to 200
    60 continue

    !     P(STOCKING) CEDAR AND HEMLOCK SERIES.      4/28/89

    PN = -6.216694 +SHAB(IHAB) +.587967*XCOSAS*SQSQ&
         &+.007416*XSINAS*SQSQ +.152539*SQSQ&
         &+SPRE(IPREP,3) +.007953*XBAA -.0000373*XBAA*XBAA&
         &+.288594*ELEV -.003952*ELEVSQ +.514807*SQREGT&
         &+.449858*SQBWAF -.017901*XCOSAS*SLO*XBAA&
         &-.006001*XSINAS*SLO*XBAA
    go to 200
    80 continue

    !     P(STOCKING) SUBALPINE FIR SERIES.

    PN = -0.430349 +SHAB(IHAB) +.246248*XCOSAS*SQSQ&
         &-.019381*XSINAS*SQSQ -.099968*SQSQ&
         &+SPRE(IPREP,4) +.136777*XBAALN +.239137*SQREGT&
         &-.111587*BWB4 +.224696*SQBWAF
    go to 200
    100 continue

    !     P(STOCKING) ALL ROADS.  12/02/86

    if (IHAB.gt.9) IEQ = IEQ+1
    PN = -2.1072788 +SSER(IEQ) +0.0111295*XBAA +0.4206679*SQREGT&
         &-0.3558347*BWB4 +0.1871430*SQBWAF
    200 continue
    return
  end subroutine ESTOCK_ESTB

end module ESTOCK_ESTB_MOD
