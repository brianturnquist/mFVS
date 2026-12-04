!============================!
!   canada/newmist : dmsum   !
!============================!
! CANADA-NEWMIST $Id$
! Checked home of DMSUM (SP08 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; canada/newmist/dmsum.f90
! keeps the legacy external procedure.
module DMSUM_MOD
  implicit none
  private
  public :: DMSUM

contains

  subroutine DMSUM(DMTRCW, IDMSHP)
    use DBCHK_MOD, only: DBCHK
    use DMCOM_MOD, only: RADIUS, VOLUME, MESH, MXHT, FPM, PIE, HLFPIE, DMRDMX
    use ARRAYS_MOD, only: HT, ICR
    implicit none

    ! **DMSUM --     DATE OF LAST REVISION:  02/23/96
    ! This code was adapted from the CVSUM subroutine of the COVER model.

    !  Purpose:
    !    This routine computes the crown radius and volume (in MESH
    ! units) for each treelist record. Further documentation can be found
    ! in: Moeur, Melinda. 1981. Crown width and foliage weight of
    ! northern Rocky Mountain Confifers. USDA Forest Service Res. Pap.
    ! INT-283.

    ! Called by:

    !     DMMTRX

    ! Other routines called:

    !     DBCHK

    ! Argument list definitions:

    !     REAL    DMTRCW  (I) Predicted maximum crown width (feet).
    !     INTEGER IDMSHP  (I) Tree crown shape category.

    ! Local variable definitions (not complete):

    !     REAL    HC          HEIGHT OF CROWN (CROWN LENGTH).
    !     REAL    BASE        HEIGHT AT CROWN BASE (BOTTOM IF SHAPE =
    !                          CONE, PARABOLOID OR NEILOID; MID-CROWN
    !                          IF SHAPE = SPHERE OR ELLIPSOID).
    !     REAL    RAD         CROWN RADIUS AT BASE.
    !     REAL    BOT         HEIGHT AT CROWN BOTTOM.
    !     INTEGER ITOP        INDEX TO HT CLASS CONTAINING CROWN TOP.
    !     INTEGER IBOT        INDEX TO HT CLASS CONTAINING CROWN BOTTOM.
    !     REAL    H1          DISTANCE FROM BASE TO LOWER PLANE OF
    !                          FRUSTRUM.
    !     REAL    H2          THICKNESS OF FRUSTRUM.
    !     REAL    R1          RADIUS OF LOWER PLANE OF FRUSTRUM.
    !     REAL    R2          RADIUS OF UPPER PLANE OF FRUSTRUM.
    !     REAL    Y1          LOWER LIMIT OF INTEGRATION.
    !     REAL    Y2          UPPER LIMIT OF INTEGRATION.
    !     REAL    CNOP(1)     HEIGHT AT LOWER LIMIT OF CROWN CLASS.
    !     REAL    CNOP(2)     HEIGHT AT UPPER LIMIT OF CROWN CLASS.
    !     REAL    UPLIM       HEIGHT AT UPPER PLANE OF CROWN FRUSTRUM.
    !     REAL    LOWLIM      HEIGHT AT LOWER PLANE OF CROWN FRUSTRUM.
    !     REAL    PAREA       PROFILE AREA OF FRUSTRUM.

    !     REAL    MSCL        Height increment (MESH scale).
    !     INTEGER DMSHAP      DM shape category

    ! Common block variables and parameters:

    !     DMRDMX  DMCOM
    !     FPM     DMCOM
    !     MESH    DMCOM
    !     MXHT    DMCOM
    !     PIE     DMCOM

    !     [FVS commons are not documented]

    ! Common blocks
    include 'PRGPRM.f90'
    include 'CONTRL.f90'
    include 'PLOT.f90'

    ! Argument list variables.

    ! Variables
    real    :: DMTRCW
    integer :: IDMSHP

    dimension DMTRCW(MAXTRE)
    dimension IDMSHP(MAXTRE)

    ! Local variables.

    logical :: DEBUG
    integer :: DMSHAP,I,J,IBOT,ITOP,IICR,J1,K
    real    :: LOWLIM,MSCL,BOT,HC,BASE,H1,H2,R1,R2
    real    :: RAD,CNOP,Y1,Y2,B1,Z1,Z2,CONST,FRUST,PAREA
    real    :: UPLIM,RAD1,RAD2

    dimension CNOP(2)

    ! The original model seems to work in units of feet. The unit we want
    ! to use here is MESH (normally 2 meters). 'MSCL' performs the scale
    ! conversion. Multiplying by 'MSCL' gives the value in feet; dividing
    ! by 'MSCL' gives a value in MESH.

    MSCL = FPM * MESH

    !     CHECK FOR DEBUG.

    call DBCHK(DEBUG, 'DMSUM', 4, ICYC)

    !     RETURN IF NOTREES OPTION IN EFFECT.

    if (ITRN .gt.0) go to 60
    if (DEBUG) write (JOSTND, 9001) ITRN
    9001 format (' ITRN =', I5,' : NOTREES : RETURN TO **DMMTRX**')
    return
    60 continue

    if (DEBUG) write (JOSTND, 9010)
    9010 format ('      I  J     FRUST    ',&
         &'TREVOL   CVOLUM    PAREA    TREAR    CAREA    BASE   UPLIM',&
         &'  LOWLIM      H1      H2      Y1      Y1')

    do I = 1,ITRN
       do J = 1,MXHT
          DMRDMX(I, J, RADIUS) = 0.
          DMRDMX(I, J, VOLUME) = 0.
       end do
    end do

    !     ENTER TREE LOOP.

    do I = 1, ITRN

       !     COMPUTE HEIGHT CLASS (MESH BAND) OF TOP OF TREE.

       ITOP = IFIX(HT(I)/(MSCL+0.0001)) + 1
       if (ITOP .gt. MXHT) ITOP = MXHT

       !     COMPUTE HEIGHT CLASS (MESH BAND) OF CROWN BOTTOM.

       BOT = HT(I) - (HT(I)*ICR(I)/100.)
       IBOT = IFIX (BOT/MSCL) + 1

       !     COMPUTE DIMENSIONS USED IN HEIGHT CLASS CALCULATIONS.

       DMSHAP = IDMSHP(I)
       IICR = ICR(I)
       HC = FLOAT(IICR) * HT(I) / 100.
       BASE = BOT
       if ((DMSHAP.eq.1) .or. (DMSHAP.eq.5)) BASE = BOT + HC / 2.
       RAD = DMTRCW(I) / 2.

       !  SET INITIAL CANOPY HEIGHTS FOR CURRENT TREE.

       CNOP(1) = MSCL * IBOT - (2. * MSCL)
       CNOP(2) = CNOP(1) + MSCL

       !  ENTER HEIGHT CLASS LOOP WITHIN CURRENT TREE.  J1 IS USED TO
       !  DECREMENT THE INDEX BY HEIGHT CLASS IF THE SHAPE IS NEILOID
       !  (I.E. DO IT UPSIDE-DOWN).

       J1 = ITOP + 1
       do J = IBOT, ITOP

          if (DMSHAP .ne.3) J1 = J
          if (DMSHAP .eq.3) J1 = J1 - 1
          do K = 1, 2
             CNOP(K) = CNOP(K) + MSCL
             230 continue
          end do
          UPLIM = AMIN1(HT(I), CNOP(2))
          if (J .eq. ITOP) UPLIM = HT(I)
          LOWLIM = AMAX1(BOT, CNOP(1))
          H1 = LOWLIM - BASE
          H2 = UPLIM - LOWLIM
          R1 = (1. - H1 / HC) * RAD
          R2 = (1. - (H1 + H2) / HC) * RAD
          Y1 = LOWLIM - BASE
          Y2 = UPLIM - BASE
          if (Y1.ge. HC) Y1 = HC
          if (Y2.ge. HC) Y2 = HC
          if (Y1.lt. -HC) Y1 = -HC
          if (Y2.lt. -HC) Y2 = -HC

          !  BRANCH ON SHAPE TO COMPUTE FRUSTRUM AND RADIUS

          go to (241, 242, 243, 244, 245), DMSHAP

          !  DMSHAPE=1   SOLID FORM=SPHERE    PLANE FORM=CIRCLE

          241 continue
          if (BASE.ge.LOWLIM) H1 = BASE - UPLIM
          B1 = HC / 2.
          if (Y1.gt. B1) Y1 = B1
          if (Y1.lt. -B1) Y1 = -B1
          if (Y2.gt. B1) Y2 = B1
          if (Y2.lt. -B1) Y2 = -B1
          Z1 = B1*B1-Y1*Y1
          Z2 = B1*B1-Y2*Y2
          if (Z1.lt.0.0) Z1 = 0.0
          if (Z2.lt.0.0) Z2 = 0.0
          CONST = 1.04720 * H2 * RAD * RAD / (HC * HC)
          FRUST = CONST* (3 * HC * HC - 12*H1*H1 - 12*H1*H2 - 4*H2*H2)
          PAREA = RAD/B1*(Y2*SQRT(Z2)+B1**2*ASIN(Y2/B1))-&
               &RAD/B1*(Y1*SQRT(Z1)+B1**2*ASIN(Y1/B1))
          go to 280

          !  DMSHAPE=2   SOLID FORM=CONE   PLANE FORM=TRIANGLE

          242 continue
          CONST = 1.04720*H2
          FRUST = CONST*(R1*R1+R2*R2+R1*R2)
          PAREA = (R1+R2)*H2
          go to 280

          !  DMSHAPE=3   SOLID FORM=NEILOID   PLANE FORM=NEILOID

          243 continue
          FRUST = (PIE*RAD*RAD*H2) -&
               &(HLFPIE*H2*RAD**2/HC)*(2*HC-2*H1-H2)
          PAREA = RAD*((Y2+.66667*HC*(1-Y2/HC)**1.5) -&
               &(Y1+.66667*HC*(1-Y1/HC)**1.5))
          go to 280

          !  DMSHAPE=4   SOLID FORM=PARABOLOID   PLANE FORM=PARABOLA

          244 continue
          FRUST = (HLFPIE*H2*RAD**2/HC)*(2*HC-2*H1-H2)
          PAREA = -RAD*1.33333*HC*((1-(Y2/HC))**1.5 - (1-(Y1/HC))**1.5)
          go to 280

          !  DMSHAPE=5   SOLID FORM=ELLIPSOID   PLANE FORM=ELLIPSE

          245 continue
          if (BASE.ge.LOWLIM) H1 = BASE - UPLIM
          B1 = HC/2.
          if (Y1.gt. B1) Y1 = B1
          if (Y1.lt. -B1) Y1 = -B1
          if (Y2.gt. B1) Y2 = B1
          if (Y2.lt. -B1) Y2 = -B1
          Z1 = B1*B1-Y1*Y1
          Z2 = B1*B1-Y2*Y2
          if (Z1.lt.0.0) Z1 = 0.0
          if (Z2.lt.0.0) Z2 = 0.0
          CONST = 1.04720*H2*RAD*RAD/(HC*HC)
          FRUST = CONST*(3*HC*HC - 12*H1*H1 - 12*H1*H2 - 4*H2*H2)
          PAREA = RAD/B1*(Y2*SQRT(Z2)+B1**2*ASIN(Y2/B1))-&
               &RAD/B1*(Y1*SQRT(Z1)+B1**2*ASIN(Y1/B1))
          280 continue

          !  Fill the RADIUS and VOLUME parts of 'DMRDMX()'.
          !   J - is Height Class
          !   I - is a Tree Record
          !  RADIUS and VOLUME measures are in MESH units.

          RAD1 = PAREA / (H2 * 2)
          RAD2 = SQRT(FRUST / (PIE * H2))

          !     if (j .gt. 4) then
          !        jjj=0
          !      endif

          DMRDMX(I, J, RADIUS) = RAD2 / MSCL
          DMRDMX(I, J, VOLUME) = FRUST / MSCL**3

          !  DEBUG OUTPUT

          !      WRITE(*, 4000) I, IDMSHP(I), RAD1, RAD2
          ! 4000 FORMAT (I4, I4, 2F10.1)

          if (DEBUG) write (JOSTND, 7000) I, J1, UPLIM, LOWLIM, H1, H2,&
               &BASE
          7000 format (I6, I3, F7.2, 5F10.2, 7F8.2)

          !  END LAYER LOOP

          290 continue
       end do

       !  END TREE LOOP

       300 continue
    end do
    return
  end subroutine DMSUM

end module DMSUM_MOD
