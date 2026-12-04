!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! UT $Id$
! Checked home of CUBRDS_UT (MOD12f). Internal callers import it from this
! module, so the compiler checks their arguments; ut/cubrds_ut.f90 keeps the
! legacy external procedure.
module CUBRDS_UT_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_UT
  implicit none
  private
  public :: CUBRDS_UT

contains

  subroutine CUBRDS_UT
    !  FORMERLY BLOCK DATA CUBRDS (SP07): ITS DATA STATEMENTS ARE NOW
    !  ASSIGNMENTS, RUN ONCE PER PROCESS BY THE VARIANT'S BLKINIT.
    use VOLSTD_MOD, only: IBTRAN, ICTRAN, BFVEQL, BFVEQS, BTRAN, CFVEQL, CFVEQS, CTRAN
    implicit none

    !  DEFAULT PARAMETERS FOR THE CUBIC AND BOARD FOOT VOLUME EQUATIONS.

    ! Common blocks
    include 'PRGPRM.f90'

    ! SPECIES ORDER FOR UTAH VARIANT:

    !  1=WB,  2=LM,  3=DF,  4=WF,  5=BS,  6=AS,  7=LP,  8=ES,  9=AF, 10=PP,
    ! 11=PI, 12=WJ, 13=GO, 14=PM, 15=RM, 16=UJ, 17=GB, 18=NC, 19=FC, 20=MC,
    ! 21=BI, 22=BE, 23=OS, 24=OH

    ! VARIANT EXPANSION:
    ! GO AND OH USE OA (OAK SP.) EQUATIONS FROM UT
    ! PM USES PI (COMMON PINYON) EQUATIONS FROM UT
    ! RM AND UJ USE WJ (WESTERN JUNIPER) EQUATIONS FROM UT
    ! GB USES BC (BRISTLECONE PINE) EQUATIONS FROM CR
    ! NC, FC, AND BE USE NC (NARROWLEAF COTTONWOOD) EQUATIONS FROM CR
    ! MC USES MC (CURL-LEAF MTN-MAHOGANY) EQUATIONS FROM SO
    ! BI USES BM (BIGLEAF MAPLE) EQUATIONS FROM SO
    ! OS USES OT (OTHER SP.) EQUATIONS FROM UT

    !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
    !  THE TRANSITION SIZE

    CFVEQS(1:7,1:10) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-0.343,      0.0,     0.0, 0.00224,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.030288,      0.0,     0.0,0.002213,     0.0,     0.0,    0.0], shape(CFVEQS(1:7,1:10)))

    CFVEQS(1:7,11:20) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], shape(CFVEQS(1:7,11:20)))

    CFVEQS(1:7,21:MAXSP_TABLE) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], shape(CFVEQS(1:7,21:MAXSP_TABLE)))

    !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
    !  THE TRANSITION SIZE

    CFVEQL(1:7,1:10) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &1.071,      0.0,     0.0, 0.00217,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &-1.557103,      0.0,     0.0,0.002474,     0.0,     0.0,    0.0], shape(CFVEQL(1:7,1:10)))

    CFVEQL(1:7,11:20) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0], shape(CFVEQL(1:7,11:20)))

    CFVEQL(1:7,21:MAXSP_TABLE) = reshape([real :: &
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488], shape(CFVEQL(1:7,21:MAXSP_TABLE)))

    !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

    ICTRAN(1:MAXSP_TABLE) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 1,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0]

    !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
    !  FOR LARGER SIZE TREES.

    CTRAN(1:MAXSP_TABLE) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &20.0,      0.0,     0.0,     0.0,  6000.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0]

    !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
    !  THE TRANSITION SIZE

    BFVEQS(1:7,1:10) = reshape([real :: &
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-18.544,      0.0,     0.0, 0.01197,     0.0,     0.0,    0.0,&
         &-6.600,      0.0,     0.0, 0.01161,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0], shape(BFVEQS(1:7,1:10)))

    BFVEQS(1:7,11:20) = reshape([real :: &
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0], shape(BFVEQS(1:7,11:20)))

    BFVEQS(1:7,21:MAXSP_TABLE) = reshape([real :: &
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0], shape(BFVEQS(1:7,21:MAXSP_TABLE)))

    !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
    !  THE TRANSITION SIZE

    BFVEQL(1:7,1:10) = reshape([real :: &
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &-21.309,      0.0,     0.0, 0.01216,     0.0,     0.0,    0.0,&
         &-6.600,      0.0,     0.0, 0.01161,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0], shape(BFVEQL(1:7,1:10)))

    BFVEQL(1:7,11:20) = reshape([real :: &
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0], shape(BFVEQL(1:7,11:20)))

    BFVEQL(1:7,21:MAXSP_TABLE) = reshape([real :: &
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0], shape(BFVEQL(1:7,21:MAXSP_TABLE)))

    !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

    IBTRAN(1:MAXSP_TABLE) = [integer :: &
         &1, 1, 0, 1, 0, 1, 0, 0, 1, 1,&
         &1, 1, 1, 1, 1, 1, 0, 0, 0, 0,&
         &0, 0, 1, 1]

    !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
    !  FOR LARGER SIZE TREES.

    BTRAN(1:MAXSP_TABLE) = [real :: &
         &21100.0,  21100.0,    21.0, 59600.0,    21.0,&
         &14600.0,      0.0,    21.0, 42800.0, 63100.0,&
         &42800.0,  42800.0, 42800.0, 42800.0, 42800.0,&
         &42800.0,      0.0,     0.0,     0.0,    20.5,&
         &20.5,      0.0, 42800.0, 42800.0]
  end subroutine CUBRDS_UT

end module CUBRDS_UT_MOD
