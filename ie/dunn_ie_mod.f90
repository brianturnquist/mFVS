!===============!
!   ie : dunn   !
!===============!
! IE $Id$
! AK, BC, BM, CI, CR, CS, EC, EM, IE, KT, LS, NE, OP, PN, SN, TT, UT, WC
! implementation of DUNN (MOD12 + SP10), renamed DUNN_IE. Each of these
! variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/dunn_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module DUNN_IE_MOD
  implicit none
  private
  public :: DUNN_IE

contains

  subroutine DUNN_IE (SS)
    implicit none

    !     THIS SUBROUTINE PROCESSES THE DUNNING SITE CODE INFORMATION
    !     ENTERED ON THE SITECODE KEYWORD. FOR INLAND EMPIRE VARIANT
    !     THIS SUBROUTINE IS A DUMMY.

    ! Variables
    real    :: SS
    real    :: RDANUW

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = SS

    return
  end subroutine DUNN_IE

end module DUNN_IE_MOD
