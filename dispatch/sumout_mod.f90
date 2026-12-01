!=======================!
!   dispatch : sumout   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for SUMOUT (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: SUMOUT_METRIC (BC, ON); SUMOUT_VBASE (AK, BM, CA, CI, CR,
! CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/sumout_ext.f90 keeps the legacy external symbols (SUMOUT) for
! callers outside the model.
module SUMOUT_MOD
  implicit none
  private

  public :: SUMOUT, SUMOUT_BIND

  abstract interface
    subroutine SUMOUT_IFACE(IOSUM,I20,ICALLF,JOPRT,JSTND2,JSUM2,LENG,MGMID,NPLT,SAMWT,ITITLE,IPTINV)
      implicit none
      integer*4 :: IOSUM(I20,LENG)
      integer :: I20
      integer :: ICALLF
      integer :: JOPRT
      integer :: JSTND2
      integer :: JSUM2
      integer :: LENG
      character(len=4) :: MGMID
      character(len=26) :: NPLT
      real :: SAMWT
      character(len=72) :: ITITLE
      integer*4 :: IPTINV
    end subroutine SUMOUT_IFACE
  end interface

  procedure(SUMOUT_IFACE), pointer :: SUMOUT_IMPL => null()

contains

  subroutine SUMOUT_BIND(IMPL)
    procedure(SUMOUT_IFACE) :: IMPL
    SUMOUT_IMPL => IMPL
  end subroutine SUMOUT_BIND

  subroutine SUMOUT(IOSUM,I20,ICALLF,JOPRT,JSTND2,JSUM2,LENG,MGMID,NPLT,SAMWT,ITITLE,IPTINV)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer*4 :: IOSUM(I20,LENG)
    integer :: I20
    integer :: ICALLF
    integer :: JOPRT
    integer :: JSTND2
    integer :: JSUM2
    integer :: LENG
    character(len=4) :: MGMID
    character(len=26) :: NPLT
    real :: SAMWT
    character(len=72) :: ITITLE
    integer*4 :: IPTINV
    if (.not.associated(SUMOUT_IMPL)) call DISPATCH_UNBOUND('SUMOUT')
    call SUMOUT_IMPL(IOSUM,I20,ICALLF,JOPRT,JSTND2,JSUM2,LENG,MGMID,NPLT,SAMWT,ITITLE,IPTINV)
  end subroutine SUMOUT

end module SUMOUT_MOD
