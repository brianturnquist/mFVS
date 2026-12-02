!=====================!
!   dispatch : vols   !
!=====================!
! DISPATCH $Id$
! Per-variant dispatcher for VOLS (SP12). Callers import the names from this
! module, so the compiler checks their arguments. Each call goes to the
! implementation that the variant's BINDIMPL routine bound when the program or
! library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: VOLS_BC (BC); VOLS_IE (AK, BM, CA, CI, CR, CS, EC, EM, IE,
! KT, LS, NC, NE, PN, SN, SO, TT, UT, WC, WS); VOLS_ON (ON); VOLS_ORGANON (OC,
! OP). dispatch/vols_ext.f90 keeps the legacy external symbols (VOLS) for
! callers outside the model.
module VOLS_MOD
  implicit none
  private

  public :: VOLS, VOLS_BIND

  abstract interface
    subroutine VOLS_IFACE()
      implicit none
    end subroutine VOLS_IFACE
  end interface

  procedure(VOLS_IFACE), pointer :: VOLS_IMPL => null()

contains

  subroutine VOLS_BIND(IMPL)
    procedure(VOLS_IFACE) :: IMPL
    VOLS_IMPL => IMPL
  end subroutine VOLS_BIND

  subroutine VOLS()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(VOLS_IMPL)) call DISPATCH_UNBOUND('VOLS')
    call VOLS_IMPL()
  end subroutine VOLS

end module VOLS_MOD
