!=========================================!
!   Compute stand mean annual increment   !
!=========================================!
! KT $Id$
! CA, CI, CS, EC, KT, LS, NC, NE, OC, ON, OP, PN, SN, WC, WS implementation of
! MAICAL (MOD12 + SP10), renamed MAICAL_KT. Each of these variants' BINDIMPL
! routine binds it to the dispatcher in dispatch/maical_mod.f90 when the
! program is loaded; callers use the dispatcher. The bodies are unchanged.
module MAICAL_KT_MOD
  implicit none
  private
  public :: MAICAL_KT

contains

  subroutine MAICAL_KT
    implicit none

    !  THIS SUBROUTINE CALCULATES THE MAI FOR THE STAND. IT IS CALLED
    !  FROM CRATET. FOR INLAND EMPIRE THIS ROUTINE IS A DUMMY.

    return
  end subroutine MAICAL_KT

end module MAICAL_KT_MOD
