!=======================!
!   dispatch : spctrn   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for SPCTRN (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: SPCTRN_BC (BC); SPCTRN_ON (ON); SPCTRN_VIE (AK, BM, CA, CI,
! CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS); SPCTRN_VLS (CS, LS,
! NE, SN). dispatch/spctrn_ext.f90 keeps the legacy external symbols (SPCTRN)
! for callers outside the model.
module SPCTRN_MOD
  implicit none
  private

  public :: SPCTRN, SPCTRN_BIND

  abstract interface
    subroutine SPCTRN_IFACE(SPCIN,ISPC1)
      implicit none
      character(len=*) :: SPCIN
      integer :: ISPC1
    end subroutine SPCTRN_IFACE
  end interface

  procedure(SPCTRN_IFACE), pointer :: SPCTRN_IMPL => null()

contains

  subroutine SPCTRN_BIND(IMPL)
    procedure(SPCTRN_IFACE) :: IMPL
    SPCTRN_IMPL => IMPL
  end subroutine SPCTRN_BIND

  subroutine SPCTRN(SPCIN,ISPC1)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=*) :: SPCIN
    integer :: ISPC1
    if (.not.associated(SPCTRN_IMPL)) call DISPATCH_UNBOUND('SPCTRN')
    call SPCTRN_IMPL(SPCIN,ISPC1)
  end subroutine SPCTRN

end module SPCTRN_MOD
