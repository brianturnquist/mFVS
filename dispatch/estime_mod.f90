!=======================!
!   dispatch : estime   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESTIME (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESTIME_AK (AK); ESTIME_ESTB (BC, BM, CA, CI, CR, CS, EC, EM,
! IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS). ESTIME has
! implementations with different argument lists, so its name is a generic
! interface with one specific per argument list and no legacy external symbol;
! each variant binds only the specific its implementation has.
module ESTIME_MOD
  implicit none
  private

  public :: ESTIME, ESTIME_ARGS0_BIND, ESTIME_ARGS2_BIND

  abstract interface
    subroutine ESTIME_ARGS0_IFACE()
      implicit none
    end subroutine ESTIME_ARGS0_IFACE
    subroutine ESTIME_ARGS2_IFACE(IEVTYR,KDT)
      implicit none
      integer :: IEVTYR
      integer :: KDT
    end subroutine ESTIME_ARGS2_IFACE
  end interface

  procedure(ESTIME_ARGS0_IFACE), pointer :: ESTIME_ARGS0_IMPL => null()
  procedure(ESTIME_ARGS2_IFACE), pointer :: ESTIME_ARGS2_IMPL => null()

  interface ESTIME
    module procedure ESTIME_ARGS0
    module procedure ESTIME_ARGS2
  end interface

contains

  subroutine ESTIME_ARGS0_BIND(IMPL)
    procedure(ESTIME_ARGS0_IFACE) :: IMPL
    ESTIME_ARGS0_IMPL => IMPL
  end subroutine ESTIME_ARGS0_BIND

  subroutine ESTIME_ARGS0()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(ESTIME_ARGS0_IMPL)) call DISPATCH_UNBOUND('ESTIME')
    call ESTIME_ARGS0_IMPL()
  end subroutine ESTIME_ARGS0

  subroutine ESTIME_ARGS2_BIND(IMPL)
    procedure(ESTIME_ARGS2_IFACE) :: IMPL
    ESTIME_ARGS2_IMPL => IMPL
  end subroutine ESTIME_ARGS2_BIND

  subroutine ESTIME_ARGS2(IEVTYR,KDT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IEVTYR
    integer :: KDT
    if (.not.associated(ESTIME_ARGS2_IMPL)) call DISPATCH_UNBOUND('ESTIME')
    call ESTIME_ARGS2_IMPL(IEVTYR,KDT)
  end subroutine ESTIME_ARGS2

end module ESTIME_MOD
