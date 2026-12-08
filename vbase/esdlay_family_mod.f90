!==============================================!
!   Estimate regeneration germination delays   !
!==============================================!
! CI, EM, IE and KT share Weibull equations for the delay from disturbance
! to germination. Each variant maps its own species to coefficient rows.
module ESDLAY_FAMILY_MOD
  implicit none
  private
  public :: ESDLAY_FAMILY

contains

  subroutine ESDLAY_FAMILY (ISPE,IAS,DRAW,DELAY)
    use ESCOMN_MOD, only: BAA, BWAF, BWB4, TIME
    use VARCFG_MOD, only: CFG_VARIANTCD
    implicit none

    integer :: ISPE,IAS,IT,IBW,IBAA,IBWSP,IROW
    real    :: DRAW,DELAY,BB,CC
    real    :: BBW(3,4),CBW(3,4),BBW1(2,4),CBW1(2,4),BBW2(2,4),CBW2(2,4)

    ! Rows 1 to 10 are the original CI equations. The remaining rows hold
    ! zero-scale classes, including the unit advance shape used by IE and EM.
    ! EM uses the subalpine fir row for species 5 and 9.
    integer, parameter :: ZERO = 11, UNIT_SHAPE = 12
    integer, parameter :: ROW_CI(19) = [ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, ZERO, &
         &ZERO, ZERO, ZERO, ZERO, ZERO, ZERO, &
         &5, ZERO ]
    integer, parameter :: ROW_IE(23) = [ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 5, &
         &UNIT_SHAPE, UNIT_SHAPE, UNIT_SHAPE, UNIT_SHAPE, UNIT_SHAPE, UNIT_SHAPE, &
         &UNIT_SHAPE, UNIT_SHAPE, UNIT_SHAPE, UNIT_SHAPE, UNIT_SHAPE, UNIT_SHAPE ]
    integer, parameter :: ROW_KT(11) = [ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 5 ]
    integer, parameter :: ROW_EM(19) = [ 1, 2, 3, ZERO, 9, ZERO, 7, 8, 9, 10, ZERO, &
         &ZERO, ZERO, ZERO, ZERO, ZERO, ZERO, &
         &5, UNIT_SHAPE ]

    real, parameter :: BSUB(3,12) = RESHAPE([ &
         &3.52946, 7.62339, 12.79801, &
         &5.23792, 7.38005, 10.42350, &
         &4.34376, 6.55916, 9.16226, &
         &4.17909, 5.88262, 8.49857, &
         &4.33094, 6.30802, 8.63060, &
         &4.16284, 7.52536, 10.20937, &
         &5.33757, 6.78727, 9.45827, &
         &5.36466, 7.44468, 9.69507, &
         &3.45725, 6.34975, 8.65545, &
         &3.81610, 5.74622, 9.36345, &
         &0., 0., 0., &
         &0.0, 0.0, 0.0 ], [3,12])

    real, parameter :: CSUB(3,12) = RESHAPE([ &
         &1.71621, 2.72466, 3.98359, &
         &3.11598, 3.04038, 2.87196, &
         &2.33194, 2.63560, 2.21663, &
         &2.47058, 2.25957, 2.00065, &
         &1.97408, 2.35053, 2.00997, &
         &2.03892, 3.12279, 2.68340, &
         &4.16994, 3.59937, 2.39138, &
         &2.89777, 2.80504, 3.27745, &
         &2.06804, 2.79933, 2.28687, &
         &3.01975, 2.09376, 1.80925, &
         &0., 0., 0., &
         &0.0, 0.0, 0.0 ], [3,12])

    real, parameter :: BADV(2,12) = RESHAPE([ &
         &6.699826, 13.431179, &
         &9.768223, 27.100242, &
         &13.121021, 22.186540, &
         &11.269182, 18.245664, &
         &13.604594, 19.605485, &
         &17.779381, 24.241344, &
         &7.358880, 32.955809, &
         &13.990273, 21.779362, &
         &21.962337, 32.176727, &
         &8.986115, 10.312660, &
         &0., 0., &
         &0.0, 0.0 ], [2,12])

    real, parameter :: CADV(2,12) = RESHAPE([ &
         &1.262533, 1.279302, &
         &1.152577, 1.319692, &
         &1.043254, 1.215651, &
         &1.122139, 1.082805, &
         &1.267057, 1.287445, &
         &1.337217, 1.540663, &
         &0.912295, 1.230540, &
         &1.051296, 1.416222, &
         &1.101266, 1.317022, &
         &1.068472, 1.470405, &
         &0., 0., &
         &1.0, 1.0 ], [2,12])

    !  SHARED SUBSEQUENT SCALE, PLOT AGES 2-7 / 8-12 / 13-20.

    data BBW/       4.01218,   5.86172,    10.61297,&
         &3.67409,   6.12256,     8.74195,&
         &5.92251,   8.62548,     8.76074,&
         &4.11555,   6.19124,     8.82962/

    !  SHARED SUBSEQUENT SHAPE, PLOT AGES 3-7 / 8-12 / 13-20.

    data CBW/       2.16561,   2.16010,     2.44953,&
         &2.19139,   2.38522,     2.03146,&
         &3.31325,   5.21269,     2.30270,&
         &1.98007,   2.84149,     2.46665/

    !  SHARED ADVANCE SCALE, BUDWORM 1-3 YEARS BEFORE HARVEST.

    data BBW1/   16.856252, 18.601097,&
         &11.393035, 19.994331,&
         &8.388204, 18.023409,&
         &20.207660, 30.052681/

    !  SHARED ADVANCE SHAPE, BUDWORM 1-3 YEARS BEFORE HARVEST.

    data CBW1/    1.165449,  1.182513,&
         &1.137030,  1.355774,&
         &1.332778,  1.502281,&
         &1.660504,  1.832537/

    !  SHARED ADVANCE SCALE, BUDWORM 4-5 YEARS BEFORE HARVEST.

    data BBW2/   18.833076, 17.660965,&
         &16.154050, 13.936793,&
         &10.587442, 16.554662,&
         &25.512363, 20.555202/

    !  SHARED ADVANCE SHAPE, BUDWORM 4-5 YEARS BEFORE HARVEST.

    data CBW2/    1.307195,  1.938481,&
         &1.330297,  1.311782,&
         &1.470496,  1.207402,&
         &1.871949,  1.248784/

    ! Select the native coefficient row before applying any budworm effects.
    select case (CFG_VARIANTCD)
    case ('CI')
       IROW = ROW_CI(ISPE)
    case ('EM')
       IROW = ROW_EM(ISPE)
    case ('IE')
       IROW = ROW_IE(ISPE)
    case default ! KT is the remaining binding.
       IROW = ROW_KT(ISPE)
    end select

    ! The budworm tables have a column for grand fir. EM's species 4 is limber pine.
    IBWSP = 0
    select case (ISPE)
    case (3)
       IBWSP = 1
    case (4)
       if (CFG_VARIANTCD.ne.'EM') IBWSP = 2
    case (8)
       IBWSP = 3
    case (9)
       IBWSP = 4
    end select

    IT = 1
    if (TIME.gt.7.5.and.TIME.lt.12.5) IT = 2
    if (TIME.gt.12.5) IT = 3
    IBW = INT(BWB4+BWAF+0.5)
    IBAA = 1
    if (BAA.gt.25.5) IBAA = 2

    if (IAS.eq.2) then
       ! Subsequent regeneration uses the plot age class.
       BB = BSUB(IT,IROW)
       CC = CSUB(IT,IROW)
       if (IBW.gt.2.and.IBWSP.gt.0) then
          BB = BBW(IT,IBWSP)
          CC = CBW(IT,IBWSP)
       end if
       DELAY = ((-(ALOG(1.0-DRAW)))**(1.0/CC))*BB
       DELAY = DELAY-4.0
    else
       ! Advance regeneration uses the pre-harvest basal area class.
       BB = BADV(IBAA,IROW)
       CC = CADV(IBAA,IROW)
       if (.not.(BWB4.lt.0.5).and.IBWSP.gt.0) then
          if (BWB4.gt.3.5) then
             BB = BBW2(IBAA,IBWSP)
             CC = CBW2(IBAA,IBWSP)
          else
             BB = BBW1(IBAA,IBWSP)
             CC = CBW1(IBAA,IBWSP)
          end if
       end if
       DELAY = ((-(ALOG(1.0-DRAW)))**(1.0/CC))*BB
       DELAY = (DELAY+3.0) *(-1.0)
    end if

    if (DELAY.ge.10.) then
       DELAY = 10.
    else if (DELAY.le.0.) then
       DELAY = 0.
    end if
  end subroutine ESDLAY_FAMILY

end module ESDLAY_FAMILY_MOD
