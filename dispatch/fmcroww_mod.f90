!========================!
!   dispatch : fmcroww   !
!========================!
! DISPATCH $Id$
! Per-variant dispatcher for FMCROWW (SP11 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FMCROWW_BASE (AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC,
! OP, PN, SO, TT, UT, WC, WS); FMCROWW_BC (BC). dispatch/fmcroww_ext.f90 keeps
! the legacy external symbols (FMCROWW) for callers outside the model.
module FMCROWW_MOD
  implicit none
  private

  public :: FMCROWW, FMCROWW_BIND

  abstract interface
    subroutine FMCROWW_IFACE(SPI,D,H,ITRNC,IC,HP,SG,XV)
      implicit none
      integer :: SPI
      real :: D
      real :: H
      integer :: ITRNC
      integer :: IC
      real :: HP
      real :: SG
      real :: XV(0:5)
    end subroutine FMCROWW_IFACE
  end interface

  procedure(FMCROWW_IFACE), pointer :: FMCROWW_IMPL => null()

contains

  subroutine FMCROWW_BIND(IMPL)
    procedure(FMCROWW_IFACE) :: IMPL
    FMCROWW_IMPL => IMPL
  end subroutine FMCROWW_BIND

  subroutine FMCROWW(SPI,D,H,ITRNC,IC,HP,SG,XV)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: SPI
    real :: D
    real :: H
    integer :: ITRNC
    integer :: IC
    real :: HP
    real :: SG
    real :: XV(0:5)
    if (.not.associated(FMCROWW_IMPL)) call DISPATCH_UNBOUND('FMCROWW')
    call FMCROWW_IMPL(SPI,D,H,ITRNC,IC,HP,SG,XV)
  end subroutine FMCROWW

end module FMCROWW_MOD
