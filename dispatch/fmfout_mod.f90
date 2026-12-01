!=======================!
!   dispatch : fmfout   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for FMFOUT (SP11 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FMFOUT_METRIC (BC, ON); FMFOUT_VBASE (AK, BM, CA, CI, CR,
! CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/fmfout_ext.f90 keeps the legacy external symbols (FMFOUT) for
! callers outside the model.
module FMFOUT_MOD
  implicit none
  private

  public :: FMFOUT, FMFOUT_BIND

  abstract interface
    subroutine FMFOUT_IFACE(IYR,FLAME,FMD,IFIRE,CFTMP)
      implicit none
      integer :: IYR
      real :: FLAME
      integer :: FMD
      integer :: IFIRE
      character(len=*) :: CFTMP
    end subroutine FMFOUT_IFACE
  end interface

  procedure(FMFOUT_IFACE), pointer :: FMFOUT_IMPL => null()

contains

  subroutine FMFOUT_BIND(IMPL)
    procedure(FMFOUT_IFACE) :: IMPL
    FMFOUT_IMPL => IMPL
  end subroutine FMFOUT_BIND

  subroutine FMFOUT(IYR,FLAME,FMD,IFIRE,CFTMP)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IYR
    real :: FLAME
    integer :: FMD
    integer :: IFIRE
    character(len=*) :: CFTMP
    if (.not.associated(FMFOUT_IMPL)) call DISPATCH_UNBOUND('FMFOUT')
    call FMFOUT_IMPL(IYR,FLAME,FMD,IFIRE,CFTMP)
  end subroutine FMFOUT

end module FMFOUT_MOD
