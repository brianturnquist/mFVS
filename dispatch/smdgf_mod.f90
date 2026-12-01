!======================!
!   dispatch : smdgf   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for SMDGF (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: SMDGF_EM (EM); SMDGF_TT (TT). dispatch/smdgf_ext.f90 keeps
! the legacy external symbols (SMDGF) for callers outside the model.
module SMDGF_MOD
  implicit none
  private

  public :: SMDGF, SMDGF_BIND

  abstract interface
    subroutine SMDGF_IFACE(ISPC,H,CR,RD,SDIAM)
      implicit none
      integer :: ISPC
      real :: H
      real :: CR
      real :: RD
      real :: SDIAM
    end subroutine SMDGF_IFACE
  end interface

  procedure(SMDGF_IFACE), pointer :: SMDGF_IMPL => null()

contains

  subroutine SMDGF_BIND(IMPL)
    procedure(SMDGF_IFACE) :: IMPL
    SMDGF_IMPL => IMPL
  end subroutine SMDGF_BIND

  subroutine SMDGF(ISPC,H,CR,RD,SDIAM)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: H
    real :: CR
    real :: RD
    real :: SDIAM
    if (.not.associated(SMDGF_IMPL)) call DISPATCH_UNBOUND('SMDGF')
    call SMDGF_IMPL(ISPC,H,CR,RD,SDIAM)
  end subroutine SMDGF

end module SMDGF_MOD
