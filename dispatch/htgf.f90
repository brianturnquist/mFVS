!=====================!
!   dispatch : htgf   !
!=====================!
! DISPATCH $Id$
! Per-variant dispatcher for HTGF, HTCONS (MOD12 + SP10). Callers import the
! names from this module, so the compiler checks their arguments. Each call
! goes to the implementation that the variant table binds at selection.
! Implementations include HTGF_CALIFORNIA (CA, OC), HTGF_PACIFIC (OP, PN, WC),
! and the separate native equations for the other variants. CA, OC, OP, PN
! and WC share HTCONS_SHARED. dispatch/htgf_ext.f90 keeps the legacy name.
module HTGF_MOD
  implicit none
  private

  public :: HTGF, HTGF_BIND, HTCONS, HTCONS_BIND

  public :: HTGF_IFACE
  public :: HTCONS_IFACE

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
