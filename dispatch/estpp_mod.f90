!======================!
!   dispatch : estpp   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESTPP (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESTPP_AK (AK); ESTPP_ESTB (CI, EM, IE, KT). ESTPP has
! implementations with different argument lists, so its name is a generic
! interface with one specific per argument list and no legacy external symbol;
! each variant binds only the specific its implementation has.
module ESTPP_MOD
  implicit none
  private

  public :: ESTPP, ESTPP_ARGS2_BIND, ESTPP_ARGS5_BIND

  abstract interface
    subroutine ESTPP_ARGS2_IFACE(VAL,TPP)
      implicit none
      real :: VAL
      real :: TPP
    end subroutine ESTPP_ARGS2_IFACE
    subroutine ESTPP_ARGS5_IFACE(VAL,IFT,DEBUG,JOSTND,TPP)
      implicit none
      real :: VAL
      integer :: IFT
      logical :: DEBUG
      integer :: JOSTND
      real :: TPP
    end subroutine ESTPP_ARGS5_IFACE
  end interface

  procedure(ESTPP_ARGS2_IFACE), pointer :: ESTPP_ARGS2_IMPL => null()
  procedure(ESTPP_ARGS5_IFACE), pointer :: ESTPP_ARGS5_IMPL => null()

  interface ESTPP
    module procedure ESTPP_ARGS2
    module procedure ESTPP_ARGS5
  end interface

contains

  subroutine ESTPP_ARGS2_BIND(IMPL)
    procedure(ESTPP_ARGS2_IFACE) :: IMPL
    ESTPP_ARGS2_IMPL => IMPL
  end subroutine ESTPP_ARGS2_BIND

  subroutine ESTPP_ARGS2(VAL,TPP)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: VAL
    real :: TPP
    if (.not.associated(ESTPP_ARGS2_IMPL)) call DISPATCH_UNBOUND('ESTPP')
    call ESTPP_ARGS2_IMPL(VAL,TPP)
  end subroutine ESTPP_ARGS2

  subroutine ESTPP_ARGS5_BIND(IMPL)
    procedure(ESTPP_ARGS5_IFACE) :: IMPL
    ESTPP_ARGS5_IMPL => IMPL
  end subroutine ESTPP_ARGS5_BIND

  subroutine ESTPP_ARGS5(VAL,IFT,DEBUG,JOSTND,TPP)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: VAL
    integer :: IFT
    logical :: DEBUG
    integer :: JOSTND
    real :: TPP
    if (.not.associated(ESTPP_ARGS5_IMPL)) call DISPATCH_UNBOUND('ESTPP')
    call ESTPP_ARGS5_IMPL(VAL,IFT,DEBUG,JOSTND,TPP)
  end subroutine ESTPP_ARGS5

end module ESTPP_MOD
