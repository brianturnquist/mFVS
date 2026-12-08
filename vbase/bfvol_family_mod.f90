!=================================!
!   Board-foot volume of a tree   !
!=================================!
! BM, EM, IE, NC and SO add the Behre top-wood volume to the
! equation forms (METHB 1 and 6) from their D2HBRK and COFBVS tables;
! NC uses the ten-argument LOGS. UT and WC use the equations alone,
! and WC keeps zero volume at zero.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   BFVOL_BM  bm/bfvol.f  BM
!   BFVOL_EM  em/bfvol.f  EM
!   BFVOL_IE  ie/bfvol.f  IE
!   BFVOL_NC  nc/bfvol.f  NC
!   BFVOL_SO  so/bfvol.f  SO
!   BFVOL_UT  ut/bfvol.f  TT, UT
!   BFVOL_WC  wc/bfvol.f  AK, CA, CR, OC, OP, PN, WC
module BFVOL_FAMILY_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_BM, MAXSP_EM, MAXSP_IE, MAXSP_NC, MAXSP_SO
  implicit none
  private
  public :: BFVOL_FAMILY

  ! Height-diameter ratios at merchantable tops, shared by the Behre forms.
  real :: BFVOL_HDRATM(100)
  data BFVOL_HDRATM/&
       &10.0, 10.0, 9.0, 8.0, 7.8, 7.65, 7.5, 7.25, 7.0, 6.75,&
       &6.5, 6.25, 18*6.0, 10*5.5, 10*5.0, 10*4.5, 10*4.0,&
       &10*3.5, 10*3.0, 10*2.5/

  ! BM Behre transition D2H and coefficients (formerly BFVOL_BM).
  real :: BFVOL_D2HBRK_BM(MAXSP_BM),BFVOL_COFBVS_BM(MAXSP_BM)
  data BFVOL_D2HBRK_BM(1:MAXSP_BM)/&
       &16917.1,  19231.8,  15763.5,  10016.7,  14883.9,  14883.9,&
       &4567.8,   6024.9,  19425.9,  14034.0,  14883.9,  14883.9,&
       &14883.9,  14883.9,  14883.9,  14883.9,  14034.0,  14883.9/
  data BFVOL_COFBVS_BM(1:MAXSP_BM)/&
       &0.01031, 0.008423, 0.008423, 0.009523, 0.009523, 0.009523,&
       &0.01031, 0.009523, 0.009523, 0.008423, 0.009523, 0.009523,&
       &0.009523, 0.009523, 0.009523, 0.009523, 0.008423, 0.009523/

  ! EM Behre transition D2H and coefficients (formerly BFVOL_EM).
  ! LM, LL, RM, AS and PB (4, 5, 6, 12, 17) use IE's LM, AF, JU, AS and AS.
  ! GA, CW, BA, PW, NC and OH (11, 13-16, 19) use IE's CO.
  real :: BFVOL_D2HBRK_EM(MAXSP_EM),BFVOL_COFBVS_EM(MAXSP_EM)
  data BFVOL_D2HBRK_EM(1:MAXSP_EM)/&
       &16917.1, 19231.8, 15763.5, 14883.9, 19425.9, 14883.9,&
       &4567.8,  6024.9, 19425.9, 14034.0, 14883.9, 14883.9,&
       &14883.9, 14883.9, 14883.9, 14883.9, 14883.9, 14883.9,&
       &14883.9/
  data BFVOL_COFBVS_EM(1:MAXSP_EM)/&
       &0.01031, 0.008423, 0.008423, 0.009523, 0.009523, 0.009523,&
       &0.01031, 0.009523, 0.009523, 0.008423, 0.009523, 0.009523,&
       &0.009523, 0.009523, 0.009523, 0.009523, 0.009523, 0.009523,&
       &0.009523/

  ! IE Behre transition D2H and coefficients (formerly BFVOL_IE).
  real :: BFVOL_D2HBRK_IE(MAXSP_IE),BFVOL_COFBVS_IE(MAXSP_IE)
  data BFVOL_D2HBRK_IE(1:MAXSP_IE)/&
       &16917.1, 19231.8, 15763.5, 10016.7, 14883.9, 29922.0,&
       &4567.8,  6024.9, 19425.9, 14034.0, 14883.9,12*14883.9/
  data BFVOL_COFBVS_IE(1:MAXSP_IE)/&
       &0.01031,0.008423,0.008423,0.009523,0.009523,0.008421,&
       &0.01031,0.009523,0.009523,0.008423,0.009523,12*0.009523/

  ! NC Behre transition D2H and coefficients (formerly BFVOL_NC).
  real :: BFVOL_D2HBRK_NC(MAXSP_NC),BFVOL_COFBVS_NC(MAXSP_NC)
  data BFVOL_D2HBRK_NC(1:MAXSP_NC)/&
       &16917.1, 19231.8, 15763.5, 10016.7, 14883.9, 29922.0,&
       &4567.8,  6024.9, 19425.9, 14034.0, 14883.9, 15763.5/
  data BFVOL_COFBVS_NC(1:MAXSP_NC)/&
       &0.01031,0.008423,0.008423,0.009523,0.009523,0.008421,&
       &0.01031,0.009523,0.009523,0.008423,0.009523,0.008423/

  ! SO Behre transition D2H and coefficients (formerly BFVOL_SO).
  real :: BFVOL_D2HBRK_SO(MAXSP_SO),BFVOL_COFBVS_SO(MAXSP_SO)
  data BFVOL_D2HBRK_SO(1:MAXSP_SO)/&
       &16917.1, 19231.8, 15763.5, 10016.7, 14883.9,&
       &29922.0,  4567.8,  6024.9, 19425.9, 14034.0,&
       &14883.9, 14883.9, 14883.9, 14883.9, 14883.9,&
       &14883.9, 14883.9, 14883.9, 14883.9, 14883.9,&
       &14883.9, 14883.9, 14883.9, 14883.9, 14883.9,&
       &14883.9, 14883.9, 14883.9, 14883.9, 14883.9,&
       &14883.9, 14883.9, 14883.9/
  data BFVOL_COFBVS_SO(1:MAXSP_SO)/&
       &0.01031, 0.008423, 0.008423, 0.009523, 0.009523,&
       &0.008421,  0.01031, 0.009523, 0.009523, 0.008423,&
       &0.009523, 0.009523, 0.009523, 0.009523, 0.009523,&
       &0.009523, 0.009523, 0.009523, 0.009523, 0.009523,&
       &0.009523, 0.009523, 0.009523, 0.009523, 0.009523,&
       &0.009523, 0.009523, 0.009523, 0.009523, 0.009523,&
       &0.009523, 0.009523, 0.009523/

  ! UT and WC never read the Behre tables.
  real, parameter :: NO_TABLE(0) = [real ::]

contains

  subroutine BFVOL_FAMILY(ISPC,D,H,D2H,BBFV,TKILL,LCONE,BARK,VMAX,ITHT,&
       &BTKFLG)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    logical :: LCONE,TKILL,BTKFLG
    integer :: ITHT,ISPC
    real    :: VMAX,BARK,BBFV,D2H,H,D

    select case (CFG_VARIANTCD)
    case ('BM')
      call BOARD_FEET(BFVOL_D2HBRK_BM,BFVOL_COFBVS_BM,BFVOL_HDRATM,&
           &.true.,.false.,.false.)
    case ('EM')
      call BOARD_FEET(BFVOL_D2HBRK_EM,BFVOL_COFBVS_EM,BFVOL_HDRATM,&
           &.true.,.false.,.false.)
    case ('IE')
      call BOARD_FEET(BFVOL_D2HBRK_IE,BFVOL_COFBVS_IE,BFVOL_HDRATM,&
           &.true.,.false.,.false.)
    case ('NC')
      call BOARD_FEET(BFVOL_D2HBRK_NC,BFVOL_COFBVS_NC,BFVOL_HDRATM,&
           &.true.,.true.,.false.)
    case ('SO')
      call BOARD_FEET(BFVOL_D2HBRK_SO,BFVOL_COFBVS_SO,BFVOL_HDRATM,&
           &.true.,.false.,.false.)
    case ('TT','UT')
      call BOARD_FEET(NO_TABLE,NO_TABLE,BFVOL_HDRATM,&
           &.false.,.false.,.false.)
    case ('AK','CA','CR','OC','OP','PN','WC')
      call BOARD_FEET(NO_TABLE,NO_TABLE,BFVOL_HDRATM,&
           &.false.,.false.,.true.)
    case default
      call DISPATCH_UNBOUND('BFVOL_FAMILY')
    end select

  contains

    subroutine BOARD_FEET(D2HBRK,COFBVS,HDRATM,TOP_WOOD,NC_LOGS,KEEP_ZERO)
      use FORMCL_MOD, only: FORMCL
      use RXDIBS_MOD, only: RXDIBS
      use LOGS_MOD, only: LOGS
      use SCALEF_MOD, only: SCALEF
      use VOLSTD_MOD, only: IBTRAN, BFMIND, BFSTMP, BFTOPD, BFVEQL, BFVEQS, BTRAN
      use PLOT_MOD, only: IFOR
      use CONTRL_MOD, only: JOSTND, METHB, DBHMIN
      implicit none

      !  ************** BOARD FOOT MERCHANTABILITY SPECIFICATIONS ********

      !  BFVOL CALCULATES BOARD FOOT VOLUME OF ANY TREE LARGER THAN A MINIMUM
      !  DBH SPECIFIED BY THE USER.  MINIMUM DBH CAN VARY BY SPECIES,
      !  BUT CANNOT BE LESS THAN 2 INCHES.  MINIMUM MERCHANTABLE DBH IS
      !  SET WITH THE BFVOLUME KEYWORD.  FOR METHB = 1-4 MERCHANTABLE
      !  TOP DIAMETER CAN BE SET TO ANY VALUE BETWEEN 2 IN. AND MINIMUM DBH.
      !  MINIMUM DBH AND TOP DIAMETER ARE ASSUMED TO BE MEASURED OUTSIDE
      !  BARK--IF DIB IS DESIRED, ALLOW FOR DOUBLE BARK THICKNESS IN
      !  SPECIFICATIONS.

      !  VOLUME CAN BE COMPUTED BY FORMULA (METHB=1 OR 2) OR BY APPLYING THE
      !  REGION 6 LOG RULES (METHB=3 OR 4).

      !  FOR METHB=1 KEMP'S EQUATIONS ARE USED.  KEMP'S EQUATIONS IMPLY
      !  SPECIFIC MERCHANTABILITY STANDARDS WHICH ARE:
      !  STANDARDS (9" MINIMUM DBH, 8" MINIMUM TOP DIAMETER, AND 1' STUMP).
      !  VOLUME ABOVE THE 8" TOP IS IGNORED.

      !  ALL PARAMETERS IN THE KEMP EQUATION FORM CAN BE REPLACED BY THE
      !  USER WITH THE BFVOLEQU KEYWORD.  IF A USER ENTERS THEIR OWN EQUATION
      !  IT IS ASSUMED TO APPLY FROM THE STUMP TO THE MERCH TOP.

      !  DEFAULT COEFFICIENTS FOR THE KEMP EQUATIONS ARE LOADED IN BLKDAT.
      !  VARIANTS OTHER THAN NORTH IDAHO MAY HAVE DEFAULT COEFFICIENTS FOR
      !  THE KEMP EQUATION FORM, BUT THEY AREN'T KEMP'S EQUATIONS. IN THIS
      !  CASE THE KEMP MERCHANTABILITY STANDARDS STATED ABOVE DO NOT APPLY.

      !  VOLUME LOSS DUE TO TOP DAMAGE (TKILL=.TRUE.) IS ESTIMATED WITH A
      !  BEHRE HYPERBOLA TAPER MODEL, WITH PARAMETERS ESTIMATED FROM TOTAL
      !  CUBIC FOOT VOLUME, HEIGHT AND DIAMETER.

      !  FOR METHB=3 OR 4, BOTH TOTAL VOLUME AND VOLUME LOSS DUE TO TOP
      !  DAMAGE ARE COMPUTED WITH THE LOG RULE.

      ! Variables
      real, intent(in) :: D2HBRK(:),COFBVS(:),HDRATM(:)
      logical, intent(in) :: TOP_WOOD,NC_LOGS,KEEP_ZERO
      logical :: LOGOK
      real    :: SMDIA(20),GLOGLN(20)
      integer :: ID,ITD,IVTD,I,INC,LAST
      integer :: NUMLOG  ! RXDIBS's integer log count (bug 79)
      real    :: TSIZE,VT,HDRATA,DTOPK,HTRUNC,TD
      real    :: DIB,FC,SMDOLD,TLOG,XLOG,SMD,PLEFT,D1SQ,FACTOR
      real    :: RDANUW
      logical :: LDANUW

      !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

      RDANUW = VMAX
      LDANUW = LCONE

      ! Initialize the volume estimate
      BBFV = 0.0

      !  TRANSFER TO STATEMENT 300 TO PROCESS WESTERN SIERRA LOG RULES.
      !  (METHB=5)

      if (METHB(ISPC).eq.5) go to 300

      !  TRANSFER TO STATEMENT 100 TO PROCESS REGION 6 LOG RULES.
      !  (METHB= 3 OR 4).

      if (METHB(ISPC).eq.3.or. METHB(ISPC).eq.4) go to 100

      !  ASSIGN TRANSITION SIZE.

      TSIZE = D
      if (IBTRAN(ISPC).gt.0) TSIZE = D2H

      if (TOP_WOOD) then
         VT = 0.0

         !  BYPASS ALLEN EQUATIONS FOR METHB = 2 OR 7 (USER DEFINED).

         if (METHB(ISPC).eq.2.or. METHB(ISPC).eq.7) go to 15
         HDRATA = H/D
         ID = INT(D-0.5)
         if (ID.gt.100) ID = 100
         ITD = INT(BFTOPD(ISPC)-0.5)
         if (ITD.gt.100) ITD = 100
         if (D2H.gt.D2HBRK(ISPC)) go to 10

         !  D2H LESS THAN D2H BREAKPOINT: COMPUTE TOP AND STEM VOLUME WITH
         !  ALLEN-ADAMS-PRAUSA EQUATIONS.

         VT = -COFBVS(ISPC)*(BFTOPD(ISPC)**3*HDRATM(ITD)-80.0)*&
              &SQRT(HDRATA/HDRATM(ID))-&
              &(BFTOPD(ISPC)**2-4.0)*0.12153
         BBFV = COFBVS(ISPC)*D2H+VT
         go to 30

         !  D2H GREATER THAN D2H BREAKPOINT:  COMPUTE TOP VOLUME WITH ALLEN-
         !  ADAMS-PRAUSA EQUATIONS AND STEM VOLUME WITH KEMP EQUATIONS.

         10 DTOPK = 0.4*D
         if (DTOPK.lt.4.0) DTOPK = 4.0
         if (DTOPK.gt.8.0) DTOPK = 8.0
         IVTD = INT(DTOPK-0.5)
         VT = COFBVS(ISPC)*SQRT(HDRATA/HDRATM(ID))*(DTOPK**3*HDRATM(IVTD)&
              &-BFTOPD(ISPC)**3*HDRATM(ITD)) -&
              &(DTOPK**2-BFTOPD(ISPC)**2)*0.12153
         15 continue
      end if

      if (TSIZE.ge.BTRAN(ISPC)) go to 20

      if (TOP_WOOD) then
         BBFV = VT + BFVEQS(1,ISPC)&
              &+ BFVEQS(2,ISPC)*D&
              &+ BFVEQS(3,ISPC)*D*H&
              &+ BFVEQS(4,ISPC)*D2H&
              &+ BFVEQS(5,ISPC)*D**BFVEQS(6,ISPC)*H**BFVEQS(7,ISPC)
      else
         BBFV = BFVEQS(1,ISPC)&
              &+ BFVEQS(2,ISPC)*D&
              &+ BFVEQS(3,ISPC)*D*H&
              &+ BFVEQS(4,ISPC)*D2H&
              &+ BFVEQS(5,ISPC)*D**BFVEQS(6,ISPC)*H**BFVEQS(7,ISPC)
      end if
      go to 30
      20 continue
      if (TOP_WOOD) then
         BBFV = VT + BFVEQL(1,ISPC)&
              &+ BFVEQL(2,ISPC)*D&
              &+ BFVEQL(3,ISPC)*D*H&
              &+ BFVEQL(4,ISPC)*D2H&
              &+ BFVEQL(5,ISPC)*D**BFVEQL(6,ISPC)*H**BFVEQL(7,ISPC)
      else
         BBFV = BFVEQL(1,ISPC)&
              &+ BFVEQL(2,ISPC)*D&
              &+ BFVEQL(3,ISPC)*D*H&
              &+ BFVEQL(4,ISPC)*D2H&
              &+ BFVEQL(5,ISPC)*D**BFVEQL(6,ISPC)*H**BFVEQL(7,ISPC)
      end if

      !  THE FOLLOWING PIECE OF FOOLISHNESS (J.E.B.) IS REQUIRED
      !  BY NATIONAL FOREST SCALING AND CRUISING RULES.  BE CAREFUL IF
      !  YOU BUY A CORRAL POLE SALE BASED ON A SCRIBNER CRUISE VOLUME.

      30 continue
      if (KEEP_ZERO) then
         if (BBFV.lt.10.0.and. BBFV.ne.0.) BBFV = 10.0
      else
         if (BBFV.lt.10.0) BBFV = 10.0
      end if

      !  SET TOPKILL FLAG AND RETURN.

      BTKFLG = .true.
      return

      !  METHB = 3 OR 4:  VOLUME COMPUTED USING ONE OF THE REGION 6 LOG
      !  RULES.  MINIMUM DBH FOR LOG RULE IS 4 INCHES.

      100 continue
      if (D.lt. BFMIND(ISPC)) return

      !  LOAD HTRUNC AND H FOR TOP DAMAGED TREES.

      HTRUNC = 0.0
      if (TKILL) HTRUNC = ITHT/100.0

      !  CALL **FORMCL** TO DETERMINE FORM CLASS

      TD = BFTOPD(ISPC)*BARK
      DIB = D*BARK
      call FORMCL(ISPC,IFOR,D,FC)

      !  CALL **RXDIBS** TO COMPUTE NUMBER OF 16FT LOGS AND EACH SMALL-
      !  END DIB

      call RXDIBS(D,FC,H,TD,SMDIA,GLOGLN,NUMLOG,JOSTND)

      !  INITIALIZE:
      !     TLOG=CUMULATIVE LENGTH OF LOGS ALREADY PROCESSED.
      !     LOGOK=SET TO FALSE WHEN LOG CONTAINING BROKEN TOP IS PROCESSED.

      SMDOLD = DIB
      TLOG = 0.0
      LOGOK = .true.
      if (METHB(ISPC).eq.4) go to 200

      !  REGION 6 EAST SIDE VOLUME (16 FOOT LOGS).  BRANCH TO STATEMENT 200
      !  FOR WESTSIDE CALCULATIONS (32 FOOT LOGS).

      do I = 1,NUMLOG

         !  EXIT LOOP IF LAST LOG INCLUDED A BROKEN TOP.

         if (.not.LOGOK) go to 120
         XLOG = GLOGLN(I)
         SMD = SMDIA(I)

         !  SET FLAG AND ADJUST THE TOP DIAMETER AND LOG LENGTH IF THIS LOG
         !  CONTAINS A DEAD TOP.

         if (TKILL .and. (TLOG+XLOG).gt.HTRUNC) then
            PLEFT = (HTRUNC-TLOG)/XLOG
            if (PLEFT.le.0.0) go to 120
            XLOG = HTRUNC-TLOG
            D1SQ = SMDOLD*SMDOLD
            SMD = SQRT(D1SQ-PLEFT*(D1SQ-SMD*SMD))
            LOGOK = .false.
         end if
         call SCALEF(SMD,XLOG,FACTOR,JOSTND)
         TLOG = TLOG+XLOG
         BBFV = BBFV+XLOG*FACTOR
         SMDOLD = SMD
         110 continue
      end do
      120 continue
      return

      !  REGION 6 WESTSIDE VOLUME.  32 FOOT LOGS; PROCESS EVERY OTHER LOG.

      200 continue
      I = 0
      INC = 2
      205 continue
      I = I+INC

      !  EXIT LOOP IF LAST LOG INCLUDED A BROKEN TOP.

      if (.not.LOGOK) go to 220
      if (INC .eq.2) then
         XLOG = GLOGLN(I)+GLOGLN(I-1)
      else
         XLOG = GLOGLN(I)
      end if
      SMD = SMDIA(I)

      !  SET FLAG AND ADJUST THE TOP DIAMETER AND LOG LENGTH IF THIS LOG
      !  CONTAINS A DEAD TOP.

      if (TKILL .and. (TLOG+XLOG).gt.HTRUNC) then
         PLEFT = (HTRUNC-TLOG)/XLOG
         if (PLEFT.le.0.0) go to 220
         XLOG = HTRUNC-TLOG
         D1SQ = SMDOLD*SMDOLD
         SMD = SQRT(D1SQ-PLEFT*(D1SQ-SMD*SMD))
         LOGOK = .false.
      end if
      call SCALEF(SMD,XLOG,FACTOR,JOSTND)
      TLOG = TLOG+XLOG
      BBFV = BBFV+XLOG*FACTOR
      SMDOLD = SMD
      if (I .lt. NUMLOG) then
         LAST = NUMLOG - I
         if (LAST .eq.1) INC = 1
         go to 205
      end if
      220 continue
      return

      !  WESTERN SIERRA LOG RULES.

      300 continue
      ITD = INT(BFTOPD(ISPC)+0.5)
      if (ITD.gt.100) ITD = 100
      if (NC_LOGS) then
         call LOGS(D,H,ITD,ITD,DBHMIN(ISPC),BFMIND(ISPC),ISPC,&
              &BFSTMP(ISPC),BBFV,JOSTND)
      else
         call LOGS(D,H,ITD,BFMIND(ISPC),ISPC,BFSTMP(ISPC),BBFV)
      end if
      BTKFLG = .true.
      return

    end subroutine BOARD_FEET

  end subroutine BFVOL_FAMILY

end module BFVOL_FAMILY_MOD
