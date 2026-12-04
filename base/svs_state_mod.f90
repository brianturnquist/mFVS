!===============================!
!   base : svs_state_mod
!===============================!
! Stand visualization objects, snag history and the independent SVS random stream.
module SVS_STATE_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: MXSVOB, ICOLIDX, IDPLOTS, IGRID, IMETRIC, IMORTCNT, IPLGEM, IRPOLES, ISVINV, &
       &JSVOUT, JSVPIC, NIMAGE, NSVOBJ, IOBJTP, IS2F, SVMSAVE, X1R1S, X2R2S, XSLOC, Y1A1S, &
       &Y2A2S, YSLOC, MXDEAD, MXCWD, ILYEAR, NCWD, NDEAD, ISNSP, ISTATUS, IYRCOD, OIDTRE, &
       &CRNDIA, CRNRTO, CWDDIA, CWDDIR, CWDLEN, CWDPIL, CWDWT, FALLDIR, HRATE, ODIA, OLEN, &
       &PBFALL, SNGCNWT, SNGDIA, SNGLEN, SPROBS, YHFHTH, YHFHTS, SVS0, SVS1, SVSS, SVSED0, &
       &SVSED1

  !     STAND VISUALIZATION (SV) DATA.

  ! Variables
  integer :: MXSVOB
  parameter (MXSVOB = 15000)

  integer :: ICOLIDX,IDPLOTS,IGRID,IMETRIC,IMORTCNT,IPLGEM,IRPOLES,ISVINV,JSVOUT,JSVPIC,NIMAGE,NSVOBJ

  integer :: IOBJTP(MXSVOB),IS2F(MXSVOB)

  real    :: SVMSAVE(MAXTRE),X1R1S(MAXPLT),X2R2S(MAXPLT),XSLOC(MXSVOB),Y1A1S(MAXPLT),Y2A2S(MAXPLT),&
       &YSLOC(MXSVOB)

  !  VARIABLE DEFINITIONS:

  !     ICOLIDX=THE COLOR INDEX VALUE, SEE SVGRND FOR DEFINITIONS.
  !     IDPLOTS= CONTROLS DRAWING PLOT BOUNDARIES, 0=NONE, 1=DRAW THEM.
  !     IGRID = THE GRID RESOLUTION FOR THE GROUND FILES (ZERO=NONE MADE).
  !     IMETRIC= CONTROLS SENDING METRIC OR IMPERIAL INFO TO SVS,
  !              0= NO (CLASSIC IMPERIAL), 1=YES (METRIC)
  !     IMORTCNT= STORES THE COUNT OF TIMES SVMORT HAS BEEN CALLED THIS CYCLE.
  !     IOBJTP= A VECTOR THAT DEFINES THE KINDS OF OBJECTS WHERE
  !             0 = THE SLOT IS OPEN
  !             1 = AN FVS TREE, SVS TREE CLASS WILL BE 99 (LIVE)
  !             2 = A SNAG RECORD
  !             3 = A TREE THAT WILL BE REMOVED AT THE END OF THE
  !                 SVOUT.  CURRENTLY A TREE THAT WILL BE REMOVED
  !                 AFTER YARDING.
  !             4 = CWD OBJECT (EXCLUSIVE OF FALLEN SNAGS)
  !             5 = A SNAG THAT WILL BE REMOVED AT THE END OF SVOUT.
  !                 CURRENTLY USED TO FLAG SALVAGED SNAGS.
  !             IOBJTP CANNOT BE A NEGATIVE VALUE, AS BEING NEGATIVE
  !             IS USED TO STORE INFORMATION FOR A SHORT TIME
  !     IPLGEM= PLOT GEOMETRY CODE, WHERE
  !            0 = SQUARE ACRE, IGNORE POINT IDENTIFICATIONS
  !            1 = A SUBDIVIDED SQUARE ACRE
  !            2 = ROUND PLOTS, IGNORE PLOT IDENTIFICATIONS
  !            3 = A SUBDIVIDED ROUND ACRE
  !     IRPOLES= CONTROLS DRAWING SCALE POLES, 0=NONE, 1=DRAW THEM.
  !     IS2F  = IF IOBJTP=1,IS2F POINTS TO TREE RECORD.
  !             IF IOBJTP=2,IS2F POINTS TO A SNAG RECORD.
  !             IF IOBJTP=4,IS2F POINTS TO A CWD RECORD.
  !             IF ZERO, THEN THE OBJECT IS ONE OF THE OBJ TYPES,
  !             BUT IT IS NOT REGISTERED WITH A ATTRIBUTE LIST.
  !     ISVINV= MAX OF ITRE() OR IPTINV, WHICH EVER IS GREATER
  !     JSVOUT= 0 IF NOT USING SV, OTHERWISE IT IS THE FILE NUMBER
  !             USED TO WRITE THE .svs FILES.
  !     JSVPIC= FILE NUMBER USED TO WRITE THE INDEX FILE.
  !     NIMAGE= IMAGE SEQUENCE NUMBER.
  !     NSVOBJ= THE NUMBER OF OBJECTS DEFINED.
  !     SVMSAVE= STORAGE LIST FOR PREVIOUSLY PROCESSED MORTALITY
  !     X1R1S,X2R2S,Y1A1S,Y2A2S = MAX,MIN COORDINATES FOR RECTANGULAR
  !             PLOTS AND MAX, MIN RADII AND ANGLES FOR CIRCULAR PLOTS
  !     XSLOC = A VECTOR OF X LOCATIONS
  !     YSLOC = A VECTOR OF Y LOCATIONS

  !     SNAG AND DOWN WOOD DATA

  ! Variables
  integer :: MXDEAD
  parameter (MXDEAD = 1000)

  !     MXCWD is set to half of MXSVOB (see SVDATA)

  integer :: MXCWD
  parameter (MXCWD = 5000)

  integer :: ILYEAR,NCWD,NDEAD

  integer :: ISNSP(MXDEAD),ISTATUS(MXDEAD),IYRCOD(MXDEAD),OIDTRE(MXDEAD)

  real    :: CRNDIA(MXDEAD),CRNRTO(MXDEAD),CWDDIA(MXCWD),CWDDIR(MXCWD),CWDLEN(MXCWD),CWDPIL(MXCWD),&
       &CWDWT(MXCWD),FALLDIR(MXDEAD),HRATE(MAXSP),ODIA(MXDEAD),OLEN(MXDEAD),PBFALL(MXDEAD),SNGCNWT(MXDEAD,&
       &0:3),SNGDIA(MXDEAD),SNGLEN(MXDEAD),SPROBS(MXDEAD,3),YHFHTH(MAXSP),YHFHTS(MAXSP)

  !  VARIABLE DEFINITIONS:

  !     CRNDIA = CROWN DIAMETER OF SNAG AT TIME OF DEATH
  !     CRNRTO = CROWN RATIO OF SNAG AT TIME OF DEATH
  !     CWDDIA = DIAMETER OF THE CWD OBJECT (ZERO IF UNUSED)
  !     CWDDIR = ORIENTATION OF THE CWD OBJECT
  !     CWDLEN = LENGTH OF THE CWD OBJECT
  !     CWDPIL = PILED(1)/UNPILED(0) STATUS OF THE CWD OBJECT
  !     CWDWT  = WEIGHT (TONS) OF CWD OBJECT
  !    FALLDIR = A VECTOR TO DETERMINE IF A SNAG IS STANDING
  !              0-360 = DIRECTION OF FALL
  !              -1    = THE SNAG IS STANDING
  !     HRATE  = THE RATE MODIFIER FOR HEIGHT LOSS
  !     ILYEAR = THE LAST YEAR ALL SNAGS WAS CALLED
  !     ISNSP  = SPECIES CODE FOR SNAG
  !    ISTATUS = STATUS OF THE SNAG
  !              (IF NEGATIVE, INDICATES THAT SNAG IS TO BE SALVAGED,
  !               AND IS REMOVED IN THE NEXT CALL TO SVOUT)
  !              0 = OPEN SLOT (NO SNAG)
  !              1 = GREEN, HARD SNAG
  !              2 = RED, HARD SNAG
  !              3 = GREY, HARD SNAG
  !              4 = GREY, SOFT SNAG
  !              5 = BLACK, RECENTLY BURNED, STILL HAS CROWN
  !              6 = BLACK, OLDER BURNED, NO CROWN
  !             90 = WWPB MORTALITY, ONE OR LESS YEARS OLD (RED)
  !             91 = WWPB MORTALITY, TWO YEARS OLD (DARK)
  !             92 = WWPB MORTALITY, 3-4 YEARS OLD (GREY)
  !     IYRCOD = THE YEAR OF DEATH
  !     NCWD   = THE TOTAL NUMBER OF CWD RECORDS, FOR SVS
  !     NDEAD  = THE TOTAL NUMBER OF SNAGS
  !     ODIA   = ORIGINAL TREE DIAMETER
  !     OIDTRE = Original IDTREE identifier that generated snag record
  !     OLEN   = ORIGINAL TREE LENGTH
  !     PBFALL = Post-burn fall rate
  !    SNGCNWT = SNAG CROWN WEIGHT BY SIZE CLASS (NOT ALL
  !              CLASSES ARE STORED): 0 : Foliage, 1 : <0.25
  !              2 :  0.25 - 1, AND 3 : 1 - 3. THESE VALUES
  !              ARE AS OF THE YEAR THE SNAG WAS BORN UNLESS
  !              THAT YEAR IS PRIOR TO THE INVENTORY YEAR.
  !     SNGDIA = Current snag diameter.
  !     SNGLEN = Current snag heights (lengths).
  !     SPROBS = Trees/ac snag stockings:
  !              SPROBS(I,1): snag recs, for original source tree rec and
  !                           year of death, created at time of mortality.
  !              SPROBS(I,2): snag recs, for original source tree rec and
  !                           year of death, that are still standing.
  !              SPROBS(I,3): expected snag/acre count for current snag
  !                           record, if fractional fall probabilities
  !                           were applied each year since death (as opposed
  !                           to actual stochastic fall prediction)
  !     YHFHTH = NUMBER OF YEARS AT WHICH HALF THE INITIAL
  !              HEIGHT HAS BEEN LOST, FOR HARD SNAGS
  !     YHFHTS = NUMBER OF YEARS AT WHICH HALF THE INITIAL
  !              HEIGHT HAS BEEN LOST, FOR SOFT SNAGS

  double precision :: SVS0,SVS1

  ! Variables
  real    :: SVSS

  !  VARIABLE DEFINITIONS:

  !    SVS0 =
  !    SVS1 =
  !    SVSS =

  ! The restart stream transfers each double-precision seed as two real words.
  real :: SVSED0(2),SVSED1(2)
  equivalence (SVSED0,SVS0),(SVSED1,SVS1)

  ! Load-time defaults formerly provided by SVBLKD.
  data NIMAGE/0/
end module SVS_STATE_MOD
