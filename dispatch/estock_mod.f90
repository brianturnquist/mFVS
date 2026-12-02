!=======================!
!   dispatch : estock   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESTOCK (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESTOCK_AK (AK); ESTOCK_ESTB (CI, EM, IE, KT). ESTOCK has
! implementations with different argument lists, so its name is a generic
! interface with one specific per argument list and no legacy external symbol;
! each variant binds only the specific its implementation has.
module ESTOCK_MOD
  implicit none
  private

  public :: ESTOCK, ESTOCK_ARGS5_BIND, ESTOCK_ARGS6_BIND

  abstract interface
    subroutine ESTOCK_ARGS5_IFACE(ELEV,IFO,XBAA,XBAALN,PN)
      implicit none
      real :: ELEV
      integer :: IFO
      real :: XBAA
      real :: XBAALN
      real :: PN
    end subroutine ESTOCK_ARGS5_IFACE
    subroutine ESTOCK_ARGS6_IFACE(ELEV,IFT,XBA,XTPA,PN,DEBUG)
      implicit none
      real :: ELEV
      integer :: IFT
      real :: XBA
      real :: XTPA
      real :: PN
      logical :: DEBUG
    end subroutine ESTOCK_ARGS6_IFACE
  end interface

  procedure(ESTOCK_ARGS5_IFACE), pointer :: ESTOCK_ARGS5_IMPL => null()
  procedure(ESTOCK_ARGS6_IFACE), pointer :: ESTOCK_ARGS6_IMPL => null()

  interface ESTOCK
    module procedure ESTOCK_ARGS5
    module procedure ESTOCK_ARGS6
  end interface

contains

  subroutine ESTOCK_ARGS5_BIND(IMPL)
    procedure(ESTOCK_ARGS5_IFACE) :: IMPL
    ESTOCK_ARGS5_IMPL => IMPL
  end subroutine ESTOCK_ARGS5_BIND

  subroutine ESTOCK_ARGS5(ELEV,IFO,XBAA,XBAALN,PN)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: ELEV
    integer :: IFO
    real :: XBAA
    real :: XBAALN
    real :: PN
    if (.not.associated(ESTOCK_ARGS5_IMPL)) call DISPATCH_UNBOUND('ESTOCK')
    call ESTOCK_ARGS5_IMPL(ELEV,IFO,XBAA,XBAALN,PN)
  end subroutine ESTOCK_ARGS5

  subroutine ESTOCK_ARGS6_BIND(IMPL)
    procedure(ESTOCK_ARGS6_IFACE) :: IMPL
    ESTOCK_ARGS6_IMPL => IMPL
  end subroutine ESTOCK_ARGS6_BIND

  subroutine ESTOCK_ARGS6(ELEV,IFT,XBA,XTPA,PN,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: ELEV
    integer :: IFT
    real :: XBA
    real :: XTPA
    real :: PN
    logical :: DEBUG
    if (.not.associated(ESTOCK_ARGS6_IMPL)) call DISPATCH_UNBOUND('ESTOCK')
    call ESTOCK_ARGS6_IMPL(ELEV,IFT,XBA,XTPA,PN,DEBUG)
  end subroutine ESTOCK_ARGS6

end module ESTOCK_MOD
