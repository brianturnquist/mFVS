!======================================================!
!   Fixed heights for species with no regen equation   !
!======================================================!
! ESADVH and ESSUBH use the same fixed heights when a species lacks
! a regeneration height equation. The groups below use each variant's
! native species numbers. Unknown species leave HHT at its input value.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   ESFIXH_CI  ci/esfixh.f  CI
!   ESFIXH_IE  ie/esfixh.f  IE
module ESFIXH_FAMILY_MOD
  implicit none
  private
  public :: ESFIXH_FAMILY

  real, parameter :: LOW_HEIGHT = 0.5, HIGH_HEIGHT = 5.0

contains

  subroutine ESFIXH_FAMILY (I,PN,HHT)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    integer :: I
    real    :: PN,HHT,HEIGHT

    HEIGHT = 0.0
    select case (CFG_VARIANTCD)
    case ('CI')
       select case (I)
       ! WHITEBARK PINE, PACIFIC YEW, WESTERN JUNIPER,
       ! CURLLEAF MOUNTAIN-MAHOGANY, LIMBER PINE
       case (11,12,14,15,16)
          HEIGHT = LOW_HEIGHT
       ! QUAKING ASPEN, BLACK COTTONWOOD, OTHER HARDWOODS
       case (13,17,19)
          HEIGHT = HIGH_HEIGHT
       end select
    case ('IE')
       select case (I)
       ! LIMBER PINE, PINYON, JUNIPER, PACIFIC YEW
       case (13,15,16,17)
          HEIGHT = LOW_HEIGHT
       ! ASPEN, COTTONWOOD, MOUNTAIN MAPLE, PAPER BIRCH, OTHER HARDWOODS
       case (18,19,20,21,22)
          HEIGHT = HIGH_HEIGHT
       end select
    case default
       call DISPATCH_UNBOUND('ESFIXH_FAMILY')
       return
    end select

    ! A valid variant always resets PN. The original also set HHT only
    ! for species in one of the two listed groups.
    PN = 0.0
    if (HEIGHT.gt.0.0) HHT = HEIGHT
  end subroutine ESFIXH_FAMILY

end module ESFIXH_FAMILY_MOD
