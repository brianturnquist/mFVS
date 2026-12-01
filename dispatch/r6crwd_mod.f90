!=======================!
!   dispatch : r6crwd   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for R6CRWD (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: R6CRWD_BC (BC); R6CRWD_VSO (AK, CA, EC, IE, KT, NC, OC, OP,
! PN, SO, WC). dispatch/r6crwd_ext.f90 keeps the legacy external symbols
! (R6CRWD) for callers outside the model.
module R6CRWD_MOD
  implicit none
  private

  public :: R6CRWD, R6CRWD_BIND

  abstract interface
    subroutine R6CRWD_IFACE(ISPC,D,H,CRWDTH)
      implicit none
      integer :: ISPC
      real :: D
      real :: H
      real :: CRWDTH
    end subroutine R6CRWD_IFACE
  end interface

  procedure(R6CRWD_IFACE), pointer :: R6CRWD_IMPL => null()

contains

  subroutine R6CRWD_BIND(IMPL)
    procedure(R6CRWD_IFACE) :: IMPL
    R6CRWD_IMPL => IMPL
  end subroutine R6CRWD_BIND

  subroutine R6CRWD(ISPC,D,H,CRWDTH)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: D
    real :: H
    real :: CRWDTH
    if (.not.associated(R6CRWD_IMPL)) call DISPATCH_UNBOUND('R6CRWD')
    call R6CRWD_IMPL(ISPC,D,H,CRWDTH)
  end subroutine R6CRWD

end module R6CRWD_MOD
