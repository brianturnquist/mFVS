!=======================!
!   dispatch : esfixh   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESFIXH (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESFIXH_CI (CI); ESFIXH_IE (IE). dispatch/esfixh_ext.f90
! keeps the legacy external symbols (ESFIXH) for callers outside the model.
module ESFIXH_MOD
  implicit none
  private

  public :: ESFIXH, ESFIXH_BIND

  abstract interface
    subroutine ESFIXH_IFACE(I,PN,HHT)
      implicit none
      integer :: I
      real :: PN
      real :: HHT
    end subroutine ESFIXH_IFACE
  end interface

  procedure(ESFIXH_IFACE), pointer :: ESFIXH_IMPL => null()

contains

  subroutine ESFIXH_BIND(IMPL)
    procedure(ESFIXH_IFACE) :: IMPL
    ESFIXH_IMPL => IMPL
  end subroutine ESFIXH_BIND

  subroutine ESFIXH(I,PN,HHT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: I
    real :: PN
    real :: HHT
    if (.not.associated(ESFIXH_IMPL)) call DISPATCH_UNBOUND('ESFIXH')
    call ESFIXH_IMPL(I,PN,HHT)
  end subroutine ESFIXH

end module ESFIXH_MOD
