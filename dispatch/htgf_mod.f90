!=====================!
!   dispatch : htgf   !
!=====================!
! DISPATCH $Id$
! Per-variant dispatcher for HTGF, HTCONS (MOD12 + SP10). Callers import the
! names from this module, so the compiler checks their arguments. Each call
! goes to the implementation that the variant's BINDIMPL routine bound when
! the program or library was loaded (base/blkinit.c runs BLKINIT, which calls
! it). Implementations: HTGF_AK (AK); HTGF_BC (BC); HTGF_BM (BM); HTGF_CA
! (CA); HTGF_CI (CI); HTGF_CR (CR); HTGF_EC (EC); HTGF_EM (EM); HTGF_IE (IE);
! HTGF_KT (KT); HTGF_LS (CS, LS, NE); HTGF_NC (NC); HTGF_OC (OC); HTGF_ON
! (ON); HTGF_OP (OP); HTGF_SN (SN); HTGF_SO (SO); HTGF_TT (TT); HTGF_UT (UT);
! HTGF_WC (PN, WC); HTGF_WS (WS). dispatch/htgf_ext.f90 keeps the legacy
! external symbols (HTGF, HTCONS) for callers outside the model.
module HTGF_MOD
  implicit none
  private

  public :: HTGF, HTGF_BIND, HTCONS, HTCONS_BIND

  abstract interface
    subroutine HTGF_IFACE()
      implicit none
    end subroutine HTGF_IFACE
    subroutine HTCONS_IFACE()
      implicit none
    end subroutine HTCONS_IFACE
  end interface

  procedure(HTGF_IFACE), pointer :: HTGF_IMPL => null()
  procedure(HTCONS_IFACE), pointer :: HTCONS_IMPL => null()

contains

  subroutine HTGF_BIND(IMPL)
    procedure(HTGF_IFACE) :: IMPL
    HTGF_IMPL => IMPL
  end subroutine HTGF_BIND

  subroutine HTGF()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(HTGF_IMPL)) call DISPATCH_UNBOUND('HTGF')
    call HTGF_IMPL()
  end subroutine HTGF

  subroutine HTCONS_BIND(IMPL)
    procedure(HTCONS_IFACE) :: IMPL
    HTCONS_IMPL => IMPL
  end subroutine HTCONS_BIND

  subroutine HTCONS()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(HTCONS_IMPL)) call DISPATCH_UNBOUND('HTCONS')
    call HTCONS_IMPL()
  end subroutine HTCONS

end module HTGF_MOD
