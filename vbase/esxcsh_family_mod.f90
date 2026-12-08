!=================================!
!   Compute excess tree heights   !
!=================================!
! CI, EM, IE and KT share the Weibull height equation. The species maps
! select its coefficient row or the variant's fixed height.
module ESXCSH_FAMILY_MOD
  implicit none
  private
  public :: ESXCSH_FAMILY

contains

  subroutine ESXCSH_FAMILY (HTMAX,HTMIN,TIME,II,DRAW,HHT)
    use VARCFG_MOD, only: CFG_VARIANTCD
    implicit none

    integer :: II,ITIME,IROW
    real    :: HHT,DRAW,TIME,HTMIN,HTMAX,CLASS,XUPPR,XX,SHIFT

    integer, parameter :: HALF_FOOT = -1, FIVE_FEET = -2
    integer, parameter :: ROW_CI(19) = [ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, HALF_FOOT, &
         &HALF_FOOT, FIVE_FEET, HALF_FOOT, HALF_FOOT, HALF_FOOT, FIVE_FEET, &
         &5, FIVE_FEET ]
    integer, parameter :: ROW_EM(19) = [ 1, 2, 3, HALF_FOOT, 9, HALF_FOOT, 7, 8, 9, 10, FIVE_FEET, &
         &FIVE_FEET, FIVE_FEET, FIVE_FEET, FIVE_FEET, FIVE_FEET, FIVE_FEET, &
         &5, FIVE_FEET ]
    integer, parameter :: ROW_IE(23) = [ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 5, &
         &2, HALF_FOOT, 9, HALF_FOOT, HALF_FOOT, HALF_FOOT, &
         &FIVE_FEET, FIVE_FEET, FIVE_FEET, FIVE_FEET, FIVE_FEET, 5 ]
    integer, parameter :: ROW_KT(11) = [ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 5 ]

    ! The ten native coefficient rows predict height class by plot age.
    ! The common shift applies to species 1 to 10 and their 2-foot-shift proxies.
    real, parameter :: COMMON_SHIFT(10) = [4.0,4.0,2.0,2.0,2.0,2.0,4.0,2.0,2.0,4.0]
    real, parameter :: BB(3,10) = RESHAPE([ &
         &2.121455, 5.060402, 5.979549, &
         &6.643726, 11.422982, 19.618871, &
         &3.816083, 8.161474, 10.987699, &
         &3.089571, 5.830185, 10.105748, &
         &3.347712, 6.806825, 13.553455, &
         &3.169513, 4.506403, 8.940539, &
         &7.360424, 10.928846, 25.214411, &
         &1.466152, 5.159270, 9.272780, &
         &2.921356, 4.581383, 10.333282, &
         &2.779221, 9.033310, 14.131212 ], [3,10])
    real, parameter :: CC(3,10) = RESHAPE([ &
         &.745850, .782170, .842171, &
         &.902909, 1.166155, 1.306380, &
         &.996732, .845413, .948037, &
         &.800681, .832278, .954081, &
         &.567768, .894628, 1.214044, &
         &.640554, .813543, .943493, &
         &1.148084, 1.232333, 1.117025, &
         &.722527, .739031, 1.125510, &
         &.885137, .871559, 1.043759, &
         &.899325, 1.074932, .930698 ], [3,10])

    select case (CFG_VARIANTCD)
    case ('CI')
       IROW = ROW_CI(II)
    case ('EM')
       IROW = ROW_EM(II)
    case ('IE')
       IROW = ROW_IE(II)
    case default ! KT is the remaining binding.
       IROW = ROW_KT(II)
    end select

    select case (IROW)
    case (HALF_FOOT)
       HHT = 0.5
    case (FIVE_FEET)
       HHT = 5.0
    case default
       ITIME = 1
       if (TIME.gt.7.5.and.TIME.lt.12.5) ITIME = 2
       if (TIME.gt.12.5) ITIME = 3

       ! IE's expanded proxy species (12, 14 and 23) have no class shift.
       SHIFT = COMMON_SHIFT(IROW)
       if (CFG_VARIANTCD.eq.'IE'.and.II.gt.11) SHIFT = 0.0
       CLASS = (HTMAX/0.2) -SHIFT
       XUPPR = 1.0-EXP(-(((CLASS-HTMIN)/BB(ITIME,IROW))**CC(ITIME,IROW)))
       XX = XUPPR*DRAW
       HHT = ((-(ALOG(1.00-XX)))**(1.0/CC(ITIME,IROW)))*BB(ITIME,IROW)+HTMIN
       HHT = 0.2*(HHT+SHIFT)
    end select
  end subroutine ESXCSH_FAMILY

end module ESXCSH_FAMILY_MOD
