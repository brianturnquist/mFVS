!======================!
!   canada/on : dunn   !
!======================!
! CANADA-ON $Id$
! ON implementation of DUNN (MOD12 + SP10), renamed DUNN_ON. The ON BINDIMPL
! routine binds it to the dispatcher in dispatch/dunn_mod.f90 when the program
! is loaded; callers use the dispatcher. The bodies are unchanged. Some units
! here use implicit typing, so the module has no IMPLICIT NONE of its own;
! each unit keeps its original typing rules.
module DUNN_ON_MOD
  private
  public :: DUNN_ON

contains

  subroutine DUNN_ON (SS)

    !     THIS SUBROUTINE ORIGINALLY IS FOR PROCESSES THE DUNNING
    !     SITE CODE INFORMATION ENTERED ON THE SITECODE KEYWORD.
    !     THE ONTARIO VARIANT DOES NOT HAVE THAT INFORMATION, BUT
    !     IT MIGHT HAVE ENTERED A NEGATIVE VALUE, MEANING TOP HEIGHT.
    !     TO AVOID CHANGING THE BASE/INITRE ROUTINE, WE WILL PUT
    !     THE NEGATIVE VALUE INTO SITEAR WHERE IT WILL BE PICKED
    !     UP IN THE SITSET ROUTINE.

    ! Common blocks
    use PLOT_MOD, only: ISISP, SITEAR
    include 'PRGPRM.f90'

    SITEAR(ISISP) = SS

    return
  end subroutine DUNN_ON

end module DUNN_ON_MOD
