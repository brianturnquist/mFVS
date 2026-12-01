!=====================!
!   dispatch : logs   !
!=====================!
! DISPATCH $Id$
! Per-variant dispatcher for LOGS (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: LOGS_AK (AK); LOGS_EM (BM, EC, EM, TT); LOGS_KT (KT);
! LOGS_NC (CS, LS, NC, SN); LOGS_UT (UT); LOGS_VBASE (CA, CI, CR, IE, NE, OC,
! OP, PN, SO, WC); LOGS_WS (WS). LOGS has implementations with different
! argument lists, so its name is a generic interface with one specific per
! argument list and no legacy external symbol; each variant binds only the
! specific its implementation has.
module LOGS_MOD
  implicit none
  private

  public :: LOGS, LOGS_ARGS7_BIND, LOGS_ARGS10_BIND

  abstract interface
    subroutine LOGS_ARGS7_IFACE(DBH,HT,IBCD,BDMIN,ISP,STMP,BV)
      implicit none
      real :: DBH
      real :: HT
      integer :: IBCD
      real :: BDMIN
      integer :: ISP
      real :: STMP
      real :: BV
    end subroutine LOGS_ARGS7_IFACE
    subroutine LOGS_ARGS10_IFACE(DBH,HT,ICCD,IBCD,CUMIN,BDMIN,ISP,CSTMP,BV,JOSTND)
      implicit none
      real :: DBH
      real :: HT
      integer :: ICCD
      integer :: IBCD
      real :: CUMIN
      real :: BDMIN
      integer :: ISP
      real :: CSTMP
      real :: BV
      integer :: JOSTND
    end subroutine LOGS_ARGS10_IFACE
  end interface

  procedure(LOGS_ARGS7_IFACE), pointer :: LOGS_ARGS7_IMPL => null()
  procedure(LOGS_ARGS10_IFACE), pointer :: LOGS_ARGS10_IMPL => null()

  interface LOGS
    module procedure LOGS_ARGS7
    module procedure LOGS_ARGS10
  end interface

contains

  subroutine LOGS_ARGS7_BIND(IMPL)
    procedure(LOGS_ARGS7_IFACE) :: IMPL
    LOGS_ARGS7_IMPL => IMPL
  end subroutine LOGS_ARGS7_BIND

  subroutine LOGS_ARGS7(DBH,HT,IBCD,BDMIN,ISP,STMP,BV)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: DBH
    real :: HT
    integer :: IBCD
    real :: BDMIN
    integer :: ISP
    real :: STMP
    real :: BV
    if (.not.associated(LOGS_ARGS7_IMPL)) call DISPATCH_UNBOUND('LOGS')
    call LOGS_ARGS7_IMPL(DBH,HT,IBCD,BDMIN,ISP,STMP,BV)
  end subroutine LOGS_ARGS7

  subroutine LOGS_ARGS10_BIND(IMPL)
    procedure(LOGS_ARGS10_IFACE) :: IMPL
    LOGS_ARGS10_IMPL => IMPL
  end subroutine LOGS_ARGS10_BIND

  subroutine LOGS_ARGS10(DBH,HT,ICCD,IBCD,CUMIN,BDMIN,ISP,CSTMP,BV,JOSTND)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: DBH
    real :: HT
    integer :: ICCD
    integer :: IBCD
    real :: CUMIN
    real :: BDMIN
    integer :: ISP
    real :: CSTMP
    real :: BV
    integer :: JOSTND
    if (.not.associated(LOGS_ARGS10_IMPL)) call DISPATCH_UNBOUND('LOGS')
    call LOGS_ARGS10_IMPL(DBH,HT,ICCD,IBCD,CUMIN,BDMIN,ISP,CSTMP,BV,JOSTND)
  end subroutine LOGS_ARGS10

end module LOGS_MOD
