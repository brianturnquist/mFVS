!=======================!
!   dispatch : maical   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for MAICAL (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: MAICAL_AK (AK); MAICAL_BM (BM, TT); MAICAL_CR (CR);
! MAICAL_EM (EM); MAICAL_IE (IE); MAICAL_KT (CA, CI, CS, EC, KT, LS, NC, NE,
! OC, ON, OP, PN, SN, WC, WS); MAICAL_SO (SO); MAICAL_UT (UT).
! dispatch/maical_ext.f90 keeps the legacy external symbols (MAICAL) for
! callers outside the model.
module MAICAL_MOD
  implicit none
  private

  public :: MAICAL, MAICAL_BIND

  abstract interface
    subroutine MAICAL_IFACE()
      implicit none
    end subroutine MAICAL_IFACE
  end interface

  procedure(MAICAL_IFACE), pointer :: MAICAL_IMPL => null()

contains

  subroutine MAICAL_BIND(IMPL)
    procedure(MAICAL_IFACE) :: IMPL
    MAICAL_IMPL => IMPL
  end subroutine MAICAL_BIND

  subroutine MAICAL()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(MAICAL_IMPL)) call DISPATCH_UNBOUND('MAICAL')
    call MAICAL_IMPL()
  end subroutine MAICAL

end module MAICAL_MOD
