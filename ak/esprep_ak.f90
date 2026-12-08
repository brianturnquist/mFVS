!====================================================!
!   Predict default site preparation probabilities   !
!====================================================!
! AK $Id$
! AK implementation of ESPREP (SP09 + MOD14), renamed ESPREP_AK. The AK
! BINDIMPL routine binds it to the dispatcher in dispatch/esprep_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module ESPREP_AK_MOD
  implicit none
  private
  public :: ESPREP_AK

contains

  subroutine ESPREP_AK (PNONE,PMECH,PBURN)
    implicit none

    !     PREDICT DEFAULT SITE PREP PROBABILITIES.

    ! Variables
    real    :: PBURN,PMECH,PNONE

    !     PROB(NO SITE PREP)

    PNONE = 1.0

    !     PROB(MECH SITE PREP)

    PMECH = 0.0

    !     PROB(BURN SITE PREP)

    PBURN = 0.0

    return
  end subroutine ESPREP_AK

end module ESPREP_AK_MOD
