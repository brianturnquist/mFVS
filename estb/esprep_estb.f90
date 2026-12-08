!====================================================!
!   Predict default site preparation probabilities   !
!====================================================!
! ESTB $Id$
! CI, EM, IE, KT implementation of ESPREP (SP09 + MOD14), renamed ESPREP_ESTB.
! Each of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/esprep_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module ESPREP_ESTB_MOD
  implicit none
  private
  public :: ESPREP_ESTB

contains

  subroutine ESPREP_ESTB (ISER,PNONE,PMECH,PBURN)
    use ESCOM2_MOD, only: XPREP
    use PLOT_MOD, only: ASPECT, BA, ELEV, SLOPE
    implicit none

    !     PREDICT DEFAULT SITE PREP PROBABILITIES.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    real    :: PBURN,PMECH,PNONE,PN
    integer :: ISER

    !     PROB(NO SITE PREP)  15:34 ON 5/5/88

    PN = 1.043151 +XPREP(1,ISER) -0.220954*COS(ASPECT)*SLOPE&
         &+0.369575*SIN(ASPECT)*SLOPE +0.769112*SLOPE&
         &+0.260178*ALOG(BA+1.0) -0.029689*ELEV
    PNONE = 1.0/(1.0+EXP(-PN))

    !     PROB(MECH SITE PREP)     16:29 ON 5/5/88

    PN = -1.852031 +XPREP(2,ISER) +0.492668*COS(ASPECT)*SLOPE&
         &+0.192020*SIN(ASPECT)*SLOPE -0.966674*SLOPE&
         &-0.085920*ALOG(BA+1.0) +0.024939*ELEV
    PMECH = 1.0/(1.0+EXP(-PN))

    !     PROB(BURN SITE PREP)

    PN = -15.195303 +XPREP(3,ISER) +0.0519477*COS(ASPECT)*SLOPE&
         &-0.6135848*SIN(ASPECT)*SLOPE -0.0890163*SLOPE -0.377915*&
         &ALOG(BA+1.0) +0.5303707*ELEV -0.0049081*ELEV*ELEV
    PBURN = 1.0/(1.0+EXP(-PN))
    return
  end subroutine ESPREP_ESTB

end module ESPREP_ESTB_MOD
