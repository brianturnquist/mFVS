!===================================================!
!   Compute bark ratio for the Pacific and Rockies   !
!===================================================!
! The Pacific variants share a table of diameter-inside-bark equation types.
! The Rockies variants share the diameter limits and surrogate equations.
! Source: ca, pn, wc, cr, tt and ut bratio.f.
module BRATIO_SHARED_MOD
  implicit none
  private
  public :: BRATIO_PACIFIC, BRATIO_ROCKIES

contains

  function BRATIO_PACIFIC(IS,D,H) result(BRATIO)
    use CONTRL_MOD, only: VARACD
    implicit none

    integer :: IS
    real    :: D,H,BRATIO,DIB,COEFF(3)

    integer, parameter :: MAP_CA(50) = [&
         &12, 5, 12, 2, 2, 2, 1, 13, 13, 10, &
         &27, 10, 3, 10, 4, 25, 25, 3, 3, 26, &
         &12, 9, 29, 10, 3, 19, 18, 17, 20, 8, &
         &16, 24, 21, 6, 16, 14, 23, 7, 16, 16, &
         &16, 28, 16, 14, 16, 16, 16, 22, 16, 29]

    ! CA: intercept/multiplier, slope/exponent, equation type.
    real, parameter :: BARK_CA(3,29) = reshape([&
         &  0.903563,  0.989388, 1., & ! FIA 202
         &   -0.1593,    0.8911, 2., & ! FIA 015
         &   -0.4448,    0.8967, 2., & ! FIA 122
         &   -0.4448,    0.8967, 2., & ! FIA 116
         &   -0.0549,    0.8374, 2., & ! FIA 081
         &   0.08360,   0.94782, 2., & ! FIA 312
         &   0.15565,   0.90182, 2., & ! FIA 431
         &  -0.30722,   0.95956, 2., & ! FIA 815
         &       0.9,       0.0, 3., & ! FIA 093
         &       0.9,       0.0, 3., & ! FIA 108
         &  0.958330,       1.0, 1., & ! FIA 098
         &  0.949670,       1.0, 1., & ! FIA 242
         &  0.933710,       1.0, 1., & ! FIA 263
         &  0.075256,   0.94373, 2., & ! FIA 351
         &  0.933290,       1.0, 1., & ! FIA 001
         &  -0.26824,   0.95767, 2., & ! FIA 818
         &  -0.17324,   0.94403, 2., & ! FIA 807
         &  -0.19128,   0.96147, 2., & ! FIA 805
         &  -0.75739,   0.93475, 2., & ! FIA 801
         &  -0.78572,   0.92472, 2., & ! FIA 811
         &   0.04817,   0.92953, 2., & ! FIA 839
         &  -0.12791,   0.96579, 2., & ! FIA 981
         & -0.013484,   0.98155, 2., & ! FIA 361
         &  -0.38289,   0.93545, 2., & ! FIA 821
         &   -0.1429,    0.8863, 2., & ! FIA 117
         &   0.93290,       0.0, 3., & ! FIA 127
         &   0.93290,       0.0, 3., & ! FIA 101
         &  -0.26824,   0.95354, 2., & ! FIA 631
         &   0.70120,   1.04862, 1.],[3,29]) ! FIA 211

    integer, parameter :: MAP_PN(39) = [&
         &2, 2, 2, 2, 2, 11, 2, 5, 5, 9, &
         &10, 4, 4, 4, 3, 1, 16, 12, 13, 12, &
         &6, 14, 14, 6, 7, 14, 14, 8, 12, 10, &
         &15, 15, 15, 14, 14, 14, 14, 10, 10]

    ! PN: intercept/multiplier, slope/exponent, equation type.
    real, parameter :: BARK_PN(3,16) = reshape([&
         &  0.903563,  0.989388, 1., & ! FIA 202
         &  0.904973,       1.0, 1., & ! FIA 015
         &  0.809427,  1.016866, 1., & ! FIA 122
         &  0.859045,       1.0, 1., & ! FIA 116
         &  0.837291,       1.0, 1., & ! FIA 081
         &   0.08360,   0.94782, 2., & ! FIA 312
         &   0.15565,   0.90182, 2., & ! FIA 431
         &    0.8558,    1.0213, 1., & ! FIA 815
         &        .9,       0.0, 3., & ! FIA 093
         &        .9,       0.0, 3., & ! FIA 108
         &  0.958330,       1.0, 1., & ! FIA 098
         &  0.949670,       1.0, 1., & ! FIA 242
         &  0.933710,       1.0, 1., & ! FIA 263
         &  0.075256,   0.94373, 2., & ! FIA 351
         &  0.933290,       1.0, 1., & ! FIA 001
         &    0.7012,   1.04862, 1.],[3,16]) ! FIA 211

    integer, parameter :: MAP_WC(39) = [&
         &2, 2, 2, 2, 2, 2, 2, 5, 5, 10, &
         &10, 4, 4, 4, 3, 1, 14, 11, 12, 11, &
         &6, 9, 9, 6, 7, 9, 9, 8, 11, 10, &
         &13, 13, 13, 9, 9, 9, 9, 1, 10]

    ! WC: intercept/multiplier, slope/exponent, equation type.
    real, parameter :: BARK_WC(3,14) = reshape([&
         &  0.903563,  0.989388, 1., & ! FIA 202
         &  0.904973,       1.0, 1., & ! FIA 015
         &  0.809427,  1.016866, 1., & ! FIA 122
         &  0.859045,       1.0, 1., & ! FIA 116
         &  0.837291,       1.0, 1., & ! FIA 081
         &   0.08360,   0.94782, 2., & ! FIA 312
         &   0.15565,   0.90182, 2., & ! FIA 431
         &    0.8558,    1.0213, 1., & ! FIA 815
         &  0.075256,  0.949670, 2., & ! FIA 351
         &       0.9,       1.0, 1., & ! FIA 108
         &  0.949670,       1.0, 1., & ! FIA 242
         &  0.933710,       1.0, 1., & ! FIA 263
         &  0.933290,       1.0, 1., & ! FIA 101
         &    0.7012,   1.04862, 1.],[3,14]) ! FIA 211

    BRATIO = 0.99
    if (D.gt.0.) then
       select case (VARACD)
       case ('CA','OC')
          COEFF = BARK_CA(:,MAP_CA(IS))
       case ('OP','PN')
          COEFF = BARK_PN(:,MAP_PN(IS))
       case default ! WC
          COEFF = BARK_WC(:,MAP_WC(IS))
       end select

       select case (int(COEFF(3)))
       case (1)
          DIB = COEFF(1)*D**COEFF(2)
          BRATIO = DIB/D
       case (2)
          DIB = COEFF(1) + COEFF(2)*D
          BRATIO = DIB/D
       case (3)
          BRATIO = COEFF(1)
       end select
    end if

    if (BRATIO .gt.0.99) BRATIO = 0.99
    if (BRATIO .lt.0.80) BRATIO = 0.80

    return
  end function BRATIO_PACIFIC

  function BRATIO_ROCKIES(IS,D,H) result(BRATIO)
    use CONTRL_MOD, only: VARACD
    use GGCOM_MOD, only: BARK1, BARK2
    implicit none

    integer :: IS,IEQN
    real    :: H,D,BRATIO,TEMD,DIB,B1,B2

    integer, parameter :: MAP_CR(38) = [&
         &2, 2, 2, 2, 2, 2, 2, 3, 3, 3, &
         &3, 1, 1, 3, 2, 1, 3, 3, 3, 2, &
         &3, 3, 3, 3, 3, 3, 3, 2, 1, 1, &
         &1, 1, 1, 1, 1, 1, 1, 3]

    integer, parameter :: MAP_TT(18) = [&
         &2, 2, 2, 1, 2, 2, 2, 2, 2, 4, &
         &1, 1, 3, 2, 3, 2, 2, 3]
    real, parameter :: BARK1_TT(18) = [&
         &0.969, 0.969, 0.867, 0., 0.956, 0.969, 0.969, 0.956, 0.937, 0.809427, &
         &0., 0., 0.94782, 0.950, 0.892, 0.9, 0.969, 0.892]
    real, parameter :: BARK2_TT(18) = [&
         &0., 0., 0., 0., 0., 0., 0., 0., 0., 1.016866, &
         &0., 0., 0.0836, 0., -0.086, 0., 0., -0.086]

    integer, parameter :: MAP_UT(24) = [&
         &3, 3, 2, 2, 3, 2, 3, 3, 2, 3, &
         &1, 1, 3, 1, 1, 1, 3, 3, 3, 2, &
         &3, 3, 3, 3]
    real, parameter :: BARK1_UT(24) = [&
         &0.9625, 0.9625, 0.867, 0.890, 0.9502, 0.950, 0.9625, 0.9502, 0.890, 0.8967, &
         &0., 0., 0.93789, 0., 0., 0., 0.9625, 0.892, 0.892, 0.9, &
         &0.94782, 0.892, 0.9625, 0.93789]
    real, parameter :: BARK2_UT(24) = [&
         &-.1141, -.1141, 0., 0., -0.2528, 0., -.1141, -.2528, 0., -.4448, &
         &0., 0., -0.24096, 0., 0., 0., -0.1141, -0.086, -0.086, 0., &
         &0.0836, -0.086, -.1141, -0.24096]

    select case (VARACD)
    case ('CR')
       IEQN = MAP_CR(IS)
       B1 = BARK1(IS)
       B2 = BARK2(IS)
    case ('TT')
       IEQN = MAP_TT(IS)
       B1 = BARK1_TT(IS)
       B2 = BARK2_TT(IS)
    case default ! UT
       IEQN = MAP_UT(IS)
       B1 = BARK1_UT(IS)
       B2 = BARK2_UT(IS)
    end select

    TEMD = D
    if (TEMD.lt.1.) TEMD = 1.

    select case (IEQN)
    case (1)
       ! Zero coefficients select the Black Hills ponderosa pine equation.
       if (B1.eq.0.0.and.B2.eq.0.0) then
          if (TEMD.gt.19.) TEMD = 19.
          BRATIO = 0.9002 - 0.3089*(1/TEMD)
       else if (VARACD.eq.'CR') then
          BRATIO = B1+B2*(1/TEMD)
       else
          BRATIO = B1+B2*D
          BRATIO = 1.0/BRATIO
       end if
    case (2)
       BRATIO = B1
    case (3)
       BRATIO = B1+B2*(1.0/TEMD)
    case (4)
       ! TT ponderosa pine uses a power equation with its own upper bound.
       BRATIO = 0.97
       if (D.gt.0.) then
          DIB = B1*D**B2
          BRATIO = DIB/D
          if (BRATIO.gt.0.97) BRATIO = 0.97
       end if
       return
    end select

    if (BRATIO .gt.0.99) BRATIO = 0.99
    if (BRATIO .lt.0.80) BRATIO = 0.80

    return
  end function BRATIO_ROCKIES

end module BRATIO_SHARED_MOD
