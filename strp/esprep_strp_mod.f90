!====================================================!
!   Predict default site preparation probabilities   !
!====================================================!
! STRP $Id$
! BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS
! implementation of ESPREP (SP09 + MOD14), renamed ESPREP_STRP. Each of these
! variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/esprep_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module ESPREP_STRP_MOD
  implicit none
  private
  public :: ESPREP_STRP

contains

  subroutine ESPREP_STRP (ISER,PNONE,PMECH,PBURN)
    implicit none

    !     PREDICT DEFAULT SITE PREP PROBABILITIES.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'ESCOMN.f90'
    include 'PLOT.f90'

    ! Variables
    real    :: PBURN,PMECH,PNONE
    integer :: ISER
    integer :: IDANUW

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    IDANUW = ISER

    !     PROB(NO SITE PREP)

    PNONE = 0.75

    !     PROB(MECH SITE PREP)

    PMECH = 0.20

    !     PROB(BURN SITE PREP)

    PBURN = 0.05
    return
  end subroutine ESPREP_STRP

end module ESPREP_STRP_MOD
