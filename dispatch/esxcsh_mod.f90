!=======================!
!   dispatch : esxcsh   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESXCSH (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESXCSH_AK (AK); ESXCSH_CI (CI); ESXCSH_EM (EM); ESXCSH_IE
! (IE); ESXCSH_KT (KT). ESXCSH has implementations with different argument
! lists, so its name is a generic interface with one specific per argument list
! and no legacy external symbol; each variant binds only the specific its
! implementation has.
module ESXCSH_MOD
  implicit none
  private

  public :: ESXCSH, ESXCSH_ARGS5_BIND, ESXCSH_ARGS6_BIND

  abstract interface
    subroutine ESXCSH_ARGS5_IFACE(TIME2,II,HHT,JOSTND,DEBUG)
      implicit none
      real :: TIME2
      integer :: II
      real :: HHT
      integer :: JOSTND
      logical :: DEBUG
    end subroutine ESXCSH_ARGS5_IFACE
    subroutine ESXCSH_ARGS6_IFACE(HTMAX,HTMIN,TIME,II,DRAW,HHT)
      implicit none
      real :: HTMAX
      real :: HTMIN
      real :: TIME
      integer :: II
      real :: DRAW
      real :: HHT
    end subroutine ESXCSH_ARGS6_IFACE
  end interface

  procedure(ESXCSH_ARGS5_IFACE), pointer :: ESXCSH_ARGS5_IMPL => null()
  procedure(ESXCSH_ARGS6_IFACE), pointer :: ESXCSH_ARGS6_IMPL => null()

  interface ESXCSH
    module procedure ESXCSH_ARGS5
    module procedure ESXCSH_ARGS6
  end interface

contains

  subroutine ESXCSH_ARGS5_BIND(IMPL)
    procedure(ESXCSH_ARGS5_IFACE) :: IMPL
    ESXCSH_ARGS5_IMPL => IMPL
  end subroutine ESXCSH_ARGS5_BIND

  subroutine ESXCSH_ARGS5(TIME2,II,HHT,JOSTND,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: TIME2
    integer :: II
    real :: HHT
    integer :: JOSTND
    logical :: DEBUG
    if (.not.associated(ESXCSH_ARGS5_IMPL)) call DISPATCH_UNBOUND('ESXCSH')
    call ESXCSH_ARGS5_IMPL(TIME2,II,HHT,JOSTND,DEBUG)
  end subroutine ESXCSH_ARGS5

  subroutine ESXCSH_ARGS6_BIND(IMPL)
    procedure(ESXCSH_ARGS6_IFACE) :: IMPL
    ESXCSH_ARGS6_IMPL => IMPL
  end subroutine ESXCSH_ARGS6_BIND

  subroutine ESXCSH_ARGS6(HTMAX,HTMIN,TIME,II,DRAW,HHT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: HTMAX
    real :: HTMIN
    real :: TIME
    integer :: II
    real :: DRAW
    real :: HHT
    if (.not.associated(ESXCSH_ARGS6_IMPL)) call DISPATCH_UNBOUND('ESXCSH')
    call ESXCSH_ARGS6_IMPL(HTMAX,HTMIN,TIME,II,DRAW,HHT)
  end subroutine ESXCSH_ARGS6

end module ESXCSH_MOD
