!====================!
!   vcovr : cvshap   !
!====================!
! VCOVR $Id$
! Checked home of CVSHAP (SP08 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; vcovr/cvshap.f90 keeps the
! legacy external procedure.
module CVSHAP_MOD
  implicit none
  private
  public :: CVSHAP

contains

  subroutine CVSHAP (LTHIN)
    use CVMAPSP_MOD, only: CVMAPSP
    use DBCHK_MOD, only: DBCHK
    use CVCOM_MOD, only: ISHAPE, TRECW
    use ARRAYS_MOD, only: DBH, HT, ICR, ISP
    use PLOT_MOD, only: OLDTPA, TPROB
    use CONTRL_MOD, only: ICYC, ITRN, JOSTND
    implicit none

    !  SUBROUTINE CVSHAP ASSIGNS EACH TREE CROWN TO ONE OF FIVE SHAPES.
    !  SHAPES ARE:
    !     ISHAPE(I)    PLANE SHAPE     SOLID FORM

    !          1       CIRCLE          SPHERE
    !          2       TRIANGLE        CONE
    !          3       NEILOID         NEILOID
    !          4       PARABOLA        PARABOLOID
    !          5       ELLIPSE         ELLIPSOID

    !  THE CLASSIFICATION FUNCTION COEFFICIENTS WERE ESTIMATED USING
    !  FISHER'S LINEAR DISCRIMINANT FUNCTIONS, INDIVIDUALLY FOR SPECIES.

    !  FOR DOCUMENTATION SEE:
    !     MOEUR, M.  MODELS FOR PREDICTING CROWN SHAPES OF NORTHERN ROCKY
    !        MOUNTAIN CONIFERS.  REPORT ON FILE, NOVEMBER 1983.

    ! 1-11 REFERRING TO ORIGINAL 11 NI SPECIES:
    !  CONST(5,11), BCL(5,11), BCR(5,11), BRAD(5,11),
    !  BDBH(5,11), BHT(5,11), BTPA(5,11) -- COEFFICIENTS
    !  CL      -- CROWN LENGTH
    !  CR      -- CROWN RATIO
    !  ISHAPE(MAXTRE) -- PREDICTED CROWN SHAPE
    !  RAD     -- CROWN RADIUS
    !  TPA     -- TREES PER ACRE
    !  SCORE(5) -- DISCRIMINANT FUNCTION SCORE

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: LTHIN,DEBUG
    integer :: I,ISPI,J
    integer :: MAPISP(49)
    real    :: TPA,RAD,CR,CL,SCORM1
    real    :: CONST(5,11),BCR(5,11),BHT(5,11),BRAD(5,11),BDBH(5,11),BCL(5,11),BTPA(5,11),SCORE(5)

    !  DATA STATEMENTS

    !   SHAPE      1        2       3       4       5
    data CONST/&
         &-13.943,-37.395,-99.000,-32.104,-32.042,&
         &-99.000,-38.278,-99.000,-44.875,-32.742,&
         &-25.380,-31.308,-35.906,-31.435,-28.185,&
         &-19.633,-23.785,-20.062,-22.012,-22.962,&
         &-19.633,-23.785,-20.062,-22.012,-22.962,&
         &-99.000,-27.573,-99.000,-22.434,-26.275,&
         &-22.322,-37.190,-99.000,-38.316,-31.988,&
         &-99.000,-46.116,-99.000,-49.990,-43.456,&
         &-24.002,-37.611,-99.000,-30.234,-36.183,&
         &-20.296,-24.195,-36.526,-26.622,-22.397,&
         &-24.002,-37.611,-99.000,-30.234,-36.183/
    data BCR/&
         &49.794,100.240,-99.00, 86.383, 94.554,&
         &-99.00,123.805,-99.00,134.780,116.554,&
         &52.715, 60.761,63.156, 61.744, 59.922,&
         &45.992, 54.464,38.042, 51.755, 53.598,&
         &45.992, 54.464,38.042, 51.755, 53.598,&
         &-99.00, 59.560,-99.00, 53.273, 55.799,&
         &73.920,104.413,-99.00,102.380, 99.877,&
         &-99.00,106.784,-99.00,110.115,100.844,&
         &56.463, 80.909,-99.00, 67.587, 78.258,&
         &45.808, 57.540,60.760, 59.567, 57.457,&
         &56.463, 80.909,-99.00, 67.587, 78.258/
    data BHT/&
         &0.48348,0.92054,-99.000,0.81786,0.85462,&
         &-99.000,1.03836,-99.000,1.00712,1.02891,&
         &1.02304,1.13332,1.28061,1.13364,1.16673,&
         &0.72015,0.88508,0.56218,0.84169,0.88962,&
         &0.72015,0.88508,0.56218,0.84169,0.88962,&
         &-99.000,1.08626,-99.000,0.98588,0.98314,&
         &0.83497,1.16782,-99.000,1.17028,1.15645,&
         &-99.000,1.60533,-99.000,1.62982,1.59203,&
         &1.25278,1.59728,-99.000,1.38587,1.58670,&
         &0.71361,0.91473,0.98645,0.89231,0.91047,&
         &1.25278,1.59728,-99.000,1.38587,1.58670/&
         &
    data BRAD/&
         &0.56507,1.11080, -99.000,1.82564, 1.32317,&
         &-99.000,1.08869, -99.000,1.81120, 0.79969,&
         &-0.10457,0.28897,-0.49614,0.07177,-0.04803,&
         &0.13463,0.35420, 0.24447,0.32306, 0.18187,&
         &0.13463,0.35420, 0.24447,0.32306, 0.18187,&
         &-99.000,0.92215, -99.000,0.91886, 0.48536,&
         &0.62301,1.69840, -99.000,1.57036, 1.08601,&
         &-99.000,1.12257, -99.000,0.86087, 0.89170,&
         &1.64765,1.72301, -99.000,1.83248, 1.53816,&
         &0.98573,0.60433, 2.22885,0.89341, 0.58180,&
         &1.64765,1.72301, -99.000,1.83248, 1.53816/&
         &
    data BCL/&
         &-0.8373,-1.5604,-99.000,-1.3933,-1.4959,&
         &-99.000,-1.9316,-99.000,-2.1712,-1.8977,&
         &-1.3082,-1.4288,-1.5055,-1.4393,-1.4367,&
         &-1.1754,-1.3304,-0.9574,-1.3074,-1.3250,&
         &-1.1754,-1.3304,-0.9574,-1.3074,-1.3250,&
         &-99.000,-1.2529,-99.000,-1.1295,-1.1502,&
         &-1.6455,-2.2164,-99.000,-2.1892,-2.1148,&
         &-99.000,-2.2233,-99.000,-2.3029,-2.1475,&
         &-1.6686,-2.0343,-99.000,-1.8193,-2.0154,&
         &-1.0722,-1.3127,-1.3903,-1.3079,-1.2973,&
         &-1.6686,-2.0343,-99.000,-1.8193,-2.0154/&
         &
    data BTPA/&
         &0.00437,0.00911,-99.000,0.00603,0.00899,&
         &-99.000,0.01548,-99.000,0.02342,0.02134,&
         &0.00634,0.00706,0.00673,0.00683,0.00673,&
         &0.00782,0.00841,0.00813,0.00778,0.00816,&
         &0.00782,0.00841,0.00813,0.00778,0.00816,&
         &-99.000,0.00896,-99.000,0.00736,0.00810,&
         &0.00600,0.00406,-99.000,0.00542,0.00613,&
         &-99.000,0.04348,-99.000,0.04908,0.05410,&
         &0.01644,0.01891,-99.000,0.01809,0.01923,&
         &0.01233,0.01068,0.01136,0.01190,0.01070,&
         &0.01644,0.01891,-99.000,0.01809,0.01923/
    data BDBH/&
         &0.05236, 0.08377,-99.0000,-0.17327, 0.22765,&
         &-99.0000,-0.14770,-99.0000, 0.25077, 0.01210,&
         &-0.40495,-0.66563,-0.42355,-0.50661,-0.54780,&
         &0.14819,-0.02081, 0.14503, 0.14760, 0.00202,&
         &0.14819,-0.02081, 0.14503, 0.14760, 0.00202,&
         &-99.0000,-0.81991,-99.0000,-0.99031,-0.33308,&
         &0.21973,-0.17842,-99.0000, 0.00182,-0.04777,&
         &-99.0000, 0.06301,-99.0000, 0.41333, 0.02430,&
         &-0.61101,-0.80165,-99.0000,-0.74084,-0.72773,&
         &-0.39061,-0.33475,-0.99571,-0.40740,-0.37839,&
         &-0.61101,-0.80165,-99.0000,-0.74084,-0.72773/

    !  MAP VARIANT SPECIES = ORIGINAL 11 SPECIES (TABLES IN **CVMAPSP**)

    call CVMAPSP (MAPISP)

    !  CHECK FOR DEBUG.

    call DBCHK(DEBUG,'CVSHAP',6,ICYC)
    if (DEBUG) write (JOSTND,7001) ICYC
    7001 format (/'**CALLING CVSHAP, CYCLE = ',I2,/,&
         &'   I  ISPI  DBH        HT        CR        CL       RAD',&
         &'       TPA                          SCORE(J)              ',&
         &'            ISHAPE')

    !  RETURN IF NOTREES OPTION IN EFFECT.

    if (ITRN .gt.0) go to 5
    if (DEBUG) write (JOSTND,9001) ITRN
    9001 format ('ITRN =', I5,' : NOTREES : RETURN TO **CVCNOP**')
    return
    5 continue

    !  SET PRE-THIN TREES PER ACRE IF THINNING HAS JUST OCCURRED.

    TPA = TPROB
    if (LTHIN) TPA = OLDTPA

    !  ENTER TREE LOOP.

    do I = 1,ITRN
       ISPI = MAPISP(ISP(I))
       RAD = TRECW(I)*.5
       CR = ICR(I)/100.
       CL = CR*HT(I)

       !  COMPUTE DISCRIMINANT SCORE FOR EACH SHAPE, AND ASSIGN SHAPE TO
       !  HIGHEST SCORE.

       SCORM1 = -999.
       do J = 1,5
          SCORE(J) = CONST(J,ISPI) +BCR(J,ISPI)*CR + BHT(J,ISPI)*HT(I) +&
               &BCL(J,ISPI)*CL + BRAD(J,ISPI)*RAD +&
               &BDBH(J,ISPI)*DBH(I) + BTPA(J,ISPI)*TPA
          if (SCORE(J) .le. SCORM1) go to 10
          ISHAPE(I) = J
          SCORM1 = SCORE(J)
          10 continue
       end do

       if (DEBUG) write (JOSTND,7000) I,ISPI,DBH(I),HT(I),CR,&
            &CL,RAD,TPA,(SCORE(J),J = 1,5),ISHAPE(I)
       7000 format (I7,I3,F6.2,5F10.2,5F12.4,I5)
       100 continue
    end do
    return
  end subroutine CVSHAP

end module CVSHAP_MOD
