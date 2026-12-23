!-----------------------------------------------------------------------------
!
! LM_EXT
!
! Modulo di servizio per i moduli di estensione di LANDMARK
! (DAM_SITING, HAND_MAP). Non modifica le strutture dati esistenti:
! le legge soltanto (dr_pt, mat_id, sdl_pt, rd_pt).
!
! Contiene:
!  - lettura di file di configurazione "chiave = valore" (commenti con ! o #)
!  - coordinate dell'angolo basso-sinistro in doppia precisione
!    (rilette da input_lm.dat: in pnt_net xllcorner/yllcorner sono real32)
!  - accesso alle celle del DTM tramite mat_id
!  - scrittura di raster ESRI ASCII (.asc) con intestazione completa
!
! Convenzioni: cella (i,j), i = riga dall'alto (1..N), j = colonna (1..M)
!   X = xll + (j - 0.5) dx ;  Y = yll + (N - i + 0.5) dy
!   (coerenti con a_rs.f90)
!
!-----------------------------------------------------------------------------
module lm_ext

use pnt_net
use ShapeFile, only: PolyLine

implicit none

real(kind=REP) :: xll_d=0.0_REP, yll_d=0.0_REP
logical :: corner_ok=.false.

contains

!-----------------------------------------------------------------------------
! file di configurazione presente?
!-----------------------------------------------------------------------------
logical function cfg_exists(fname)
character(len=*), intent(in) :: fname
inquire(file=fname, exist=cfg_exists)
end function cfg_exists

!-----------------------------------------------------------------------------
! minuscolo
!-----------------------------------------------------------------------------
function lower(s) result(t)
character(len=*), intent(in) :: s
character(len=len(s)) :: t
integer :: k, c
t=s
do k=1,len(s)
   c=iachar(s(k:k))
   if (c>=65 .and. c<=90) t(k:k)=achar(c+32)
end do
end function lower

!-----------------------------------------------------------------------------
! legge la riga "chiave = valori" (chiave senza distinzione maiuscole) e
! restituisce la stringa dei valori; found=.false. se la chiave non c'e'
!-----------------------------------------------------------------------------
subroutine cfg_line(fname, key, val, found)
character(len=*), intent(in) :: fname, key
character(len=*), intent(out) :: val
logical, intent(out) :: found
character(len=512) :: row
integer :: u, ios, ie, ic
found=.false.
val=''
open(newunit=u, file=fname, status='old', action='read', iostat=ios)
if (ios /= 0) return
do
   read(u,'(a)',iostat=ios) row
   if (ios /= 0) exit
   ic=scan(row,'!#')
   if (ic > 0) row=row(:ic-1)
   ie=index(row,'=')
   if (ie == 0) cycle
   if (trim(adjustl(lower(row(:ie-1)))) == trim(lower(key))) then
      val=adjustl(row(ie+1:))
      found=.true.
      exit
   end if
end do
close(u)
end subroutine cfg_line

!-----------------------------------------------------------------------------
! valore reale con default
!-----------------------------------------------------------------------------
real(kind=REP) function cfg_real(fname, key, default)
character(len=*), intent(in) :: fname, key
real(kind=REP), intent(in) :: default
character(len=512) :: val
logical :: found
integer :: ios
cfg_real=default
call cfg_line(fname, key, val, found)
if (.not. found) return
read(val,*,iostat=ios) cfg_real
if (ios /= 0) then
   write(6,*) 'LM_EXT: valore non valido per ', trim(key), ' in ', trim(fname), ': uso default'
   cfg_real=default
end if
end function cfg_real

!-----------------------------------------------------------------------------
! lista di reali (es. "H_list = 10 20 30"); n = numero di valori letti
!-----------------------------------------------------------------------------
subroutine cfg_list(fname, key, arr, n)
character(len=*), intent(in) :: fname, key
real(kind=REP), dimension(:), allocatable, intent(out) :: arr
integer, intent(out) :: n
character(len=512) :: val
logical :: found
real(kind=REP) :: tmp(200)
integer :: ios, k
n=0
call cfg_line(fname, key, val, found)
if (.not. found) then
   allocate(arr(0))
   return
end if
do k=200,1,-1
   read(val,*,iostat=ios) tmp(1:k)
   if (ios == 0) then
      n=k
      exit
   end if
end do
allocate(arr(n))
if (n > 0) arr=tmp(1:n)
end subroutine cfg_list

!-----------------------------------------------------------------------------
! coordinate dell'angolo basso-sinistro in doppia precisione da input_lm.dat
! (5a e 6a riga con "=", come in load_data.f90); in mancanza usa i valori real32
!-----------------------------------------------------------------------------
subroutine read_corner_dp()
character(len=512) :: row
integer :: u, ios, ie, cnt
real(kind=REP) :: v
if (corner_ok) return
xll_d=real(xllcorner,REP)
yll_d=real(yllcorner,REP)
open(newunit=u, file='input_lm.dat', status='old', action='read', iostat=ios)
if (ios == 0) then
   cnt=0
   do
      read(u,'(a)',iostat=ios) row
      if (ios /= 0) exit
      ie=index(row,'=')
      if (ie == 0) cycle
      cnt=cnt+1
      if (cnt == 5 .or. cnt == 6) then
         read(row(ie+1:),*,iostat=ios) v
         if (ios == 0) then
            if (cnt == 5) xll_d=v
            if (cnt == 6) yll_d=v
         end if
      end if
      if (cnt >= 6) exit
   end do
   close(u)
end if
corner_ok=.true.
end subroutine read_corner_dp

!-----------------------------------------------------------------------------
! coordinate del centro cella
!-----------------------------------------------------------------------------
real(kind=REP) function cell_x(j)
integer(kind=ISP), intent(in) :: j
cell_x=xll_d+(real(j,REP)-0.5_REP)*real(delta_x,REP)
end function cell_x

real(kind=REP) function cell_y(i)
integer(kind=ISP), intent(in) :: i
cell_y=yll_d+(real(N,REP)-real(i,REP)+0.5_REP)*real(delta_y,REP)
end function cell_y

!-----------------------------------------------------------------------------
! id del punto di drenaggio della cella (i,j); 0 se fuori griglia o nodata
!-----------------------------------------------------------------------------
integer(kind=ISP) function cell_id(i,j)
integer(kind=ISP), intent(in) :: i, j
cell_id=0_ISP
if (i < 1 .or. i > N .or. j < 1 .or. j > M) return
if (associated(mat_id(2*i-1,2*j-1)%id_pnt)) cell_id=mat_id(2*i-1,2*j-1)%id_pnt
end function cell_id

!-----------------------------------------------------------------------------
! id del punto a valle (fldir_ss); 0 se assente (sbocco)
!-----------------------------------------------------------------------------
integer(kind=ISP) function down_id(id)
integer(kind=ISP), intent(in) :: id
down_id=0_ISP
if (associated(dr_pt(id)%fldir_ss)) down_id=dr_pt(id)%fldir_ss
end function down_id

!-----------------------------------------------------------------------------
! raster ESRI ASCII
!-----------------------------------------------------------------------------
subroutine write_asc(fname, arr, nd)
character(len=*), intent(in) :: fname
real(kind=RSP), dimension(:,:), intent(in) :: arr
real(kind=RSP), intent(in) :: nd
integer :: u, ir, ic
call read_corner_dp()
open(newunit=u, file=fname, status='replace', action='write')
write(u,'(a,i0)') 'ncols ', M
write(u,'(a,i0)') 'nrows ', N
write(u,'(a,f0.4)') 'xllcorner ', xll_d
write(u,'(a,f0.4)') 'yllcorner ', yll_d
write(u,'(a,f0.4)') 'cellsize ', real(delta_x,REP)
write(u,'(a,f0.2)') 'NODATA_value ', real(nd,REP)
do ir=1,N
   write(u,'(*(1x,g0.6))') (arr(ir,ic), ic=1,M)
end do
close(u)
if (abs(delta_x-delta_y) > 1.0e-3) write(6,*) 'LM_EXT: dx /= dy, il formato .asc assume celle quadrate (cellsize = dx)'
end subroutine write_asc

subroutine write_asc_int(fname, arr, nd)
character(len=*), intent(in) :: fname
integer(kind=ISP), dimension(:,:), intent(in) :: arr
integer(kind=ISP), intent(in) :: nd
integer :: u, ir, ic
call read_corner_dp()
open(newunit=u, file=fname, status='replace', action='write')
write(u,'(a,i0)') 'ncols ', M
write(u,'(a,i0)') 'nrows ', N
write(u,'(a,f0.4)') 'xllcorner ', xll_d
write(u,'(a,f0.4)') 'yllcorner ', yll_d
write(u,'(a,f0.4)') 'cellsize ', real(delta_x,REP)
write(u,'(a,i0)') 'NODATA_value ', nd
do ir=1,N
   write(u,'(*(1x,i0))') (arr(ir,ic), ic=1,M)
end do
close(u)
end subroutine write_asc_int

!-----------------------------------------------------------------------------
! accodamento a un vettore allocabile di interi (raddoppio della capacita')
!-----------------------------------------------------------------------------
subroutine push_int(v, n, x)
integer(kind=ISP), dimension(:), allocatable, intent(inout) :: v
integer(kind=ISP), intent(inout) :: n
integer(kind=ISP), intent(in) :: x
integer(kind=ISP), dimension(:), allocatable :: t
if (.not. allocated(v)) allocate(v(1024))
if (n >= size(v)) then
   allocate(t(2*size(v)))
   t(1:n)=v(1:n)
   call move_alloc(t,v)
end if
n=n+1
v(n)=x
end subroutine push_int

subroutine push_real(v, n, x)
real(kind=REP), dimension(:), allocatable, intent(inout) :: v
integer(kind=ISP), intent(in) :: n          ! nuova posizione (gia' incrementata dal chiamante)
real(kind=REP), intent(in) :: x
real(kind=REP), dimension(:), allocatable :: t
if (.not. allocated(v)) allocate(v(1024))
if (n > size(v)) then
   allocate(t(max(2*size(v),n)))
   t(1:size(v))=v
   call move_alloc(t,v)
end if
v(n)=x
end subroutine push_real

!--------------------------------------------------------------------------
! contorno di un insieme di celle come poligono shapefile (tipo 5).
! I lati di cella di confine sono orientati con l'interno a destra (anelli
! esterni in senso orario, buchi in senso antiorario) e concatenati nei vertici
! della griglia. Nei vertici toccati da due celle solo in diagonale si gira a
! destra; se il percorso ripassa da un vertice gia' visitato, il tratto chiuso
! diventa un anello a se': cosi' ogni anello e' semplice (geometria valida).
! I vertici allineati sono eliminati.
subroutine cells_polygon(nc_, ci, cj, P)
integer, intent(in) :: nc_
integer(kind=ISP), dimension(:), intent(in) :: ci, cj
type(PolyLine), intent(inout) :: P
integer :: i1, i2, j1, j2, nr, ncl, a, b, t, d, dn, q, sa_, sb_, np_, npart, cand(3), e_, top, pos, k1, k2, kk
logical, dimension(:,:), allocatable :: msk
integer, dimension(:,:), allocatable :: nout, vis
integer, dimension(:,:,:), allocatable :: dout
integer, dimension(:), allocatable :: sta, stb, pst, tmpi
real(kind=REP), dimension(:), allocatable :: px, py, tmpr
integer, parameter :: da(4)=(/0,1,0,-1/), db(4)=(/1,0,-1,0/)   ! 1=E 2=S 3=O 4=N
i1=minval(ci(1:nc_)); i2=maxval(ci(1:nc_)); j1=minval(cj(1:nc_)); j2=maxval(cj(1:nc_))
nr=i2-i1+1; ncl=j2-j1+1
allocate(msk(0:nr+1,0:ncl+1), nout(0:nr,0:ncl), vis(0:nr,0:ncl), dout(2,0:nr,0:ncl))
msk=.false.; nout=0; vis=0
do t=1,nc_
   msk(ci(t)-i1+1, cj(t)-j1+1)=.true.
end do
do a=1,nr
   do b=1,ncl
      if (.not. msk(a,b)) cycle
      if (.not. msk(a-1,b)) then; nout(a-1,b-1)=nout(a-1,b-1)+1; dout(nout(a-1,b-1),a-1,b-1)=1; end if
      if (.not. msk(a,b+1)) then; nout(a-1,b)=nout(a-1,b)+1;     dout(nout(a-1,b),a-1,b)=2;     end if
      if (.not. msk(a+1,b)) then; nout(a,b)=nout(a,b)+1;         dout(nout(a,b),a,b)=3;         end if
      if (.not. msk(a,b-1)) then; nout(a,b-1)=nout(a,b-1)+1;     dout(nout(a,b-1),a,b-1)=4;     end if
   end do
end do
allocate(sta(4*nc_+8), stb(4*nc_+8), px(4*nc_+16), py(4*nc_+16), pst(nc_+4))
np_=0; npart=0
do sa_=0,nr
   do sb_=0,ncl
      do while (nout(sa_,sb_) > 0)
         top=1; sta(1)=sa_; stb(1)=sb_; vis(sa_,sb_)=1
         a=sa_; b=sb_; d=0
         do
            dn=0
            if (d == 0) then
               if (nout(a,b) > 0) dn=dout(1,a,b)
            else
               cand=(/mod(d,4)+1, d, mod(d+2,4)+1/)      ! destra, dritto, sinistra
               do q=1,3
                  do e_=1,nout(a,b)
                     if (dout(e_,a,b) == cand(q)) then
                        dn=cand(q); exit
                     end if
                  end do
                  if (dn /= 0) exit
               end do
            end if
            if (dn == 0) exit
            do e_=1,nout(a,b)                           ! toglie il lato percorso
               if (dout(e_,a,b) == dn) then
                  dout(e_,a,b)=dout(nout(a,b),a,b); nout(a,b)=nout(a,b)-1; exit
               end if
            end do
            a=a+da(dn); b=b+db(dn); d=dn
            pos=vis(a,b)
            if (pos > 0) then
               ! anello chiuso: vertici pos..top piu' il vertice di chiusura
               npart=npart+1
               if (npart > size(pst)) then
                  allocate(tmpi(2*size(pst))); tmpi(1:size(pst))=pst; call move_alloc(tmpi, pst)
               end if
               pst(npart)=np_
               do kk=pos,top+1
                  if (kk <= top) then
                     k1=sta(kk); k2=stb(kk)
                  else
                     k1=sta(pos); k2=stb(pos)
                  end if
                  if (kk > pos .and. kk <= top) then        ! salta i vertici allineati
                     if ((sta(kk-1) == k1 .and. k1 == sta(kk+1-merge(top+1-pos,0,kk == top))) .or. &
                         (stb(kk-1) == k2 .and. k2 == stb(kk+1-merge(top+1-pos,0,kk == top)))) cycle
                  end if
                  if (np_ >= size(px)) then
                     allocate(tmpr(2*size(px))); tmpr(1:np_)=px(1:np_); call move_alloc(tmpr, px)
                     allocate(tmpr(2*size(py))); tmpr(1:np_)=py(1:np_); call move_alloc(tmpr, py)
                  end if
                  np_=np_+1
                  px(np_)=xll_d+real(j1-1+k2,REP)*real(delta_x,REP)
                  py(np_)=yll_d+real(N-(i1-1+k1),REP)*real(delta_y,REP)
               end do
               do kk=pos+1,top
                  vis(sta(kk),stb(kk))=0
               end do
               top=pos
            else
               top=top+1
               if (top > size(sta)) then
                  allocate(tmpi(2*size(sta))); tmpi(1:size(sta))=sta; call move_alloc(tmpi, sta)
                  allocate(tmpi(2*size(stb))); tmpi(1:size(stb))=stb; call move_alloc(tmpi, stb)
               end if
               sta(top)=a; stb(top)=b; vis(a,b)=top
            end if
         end do
         do kk=1,top
            vis(sta(kk),stb(kk))=0
         end do
      end do
   end do
end do
P%ShapeType=5; P%numPoints=np_; P%numParts=npart
allocate(P%Points(np_), P%PartIndex(npart))
do t=1,np_
   P%Points(t)%x=px(t); P%Points(t)%y=py(t)
end do
P%PartIndex=pst(1:npart)
deallocate(msk, nout, vis, dout, sta, stb, px, py, pst)
end subroutine cells_polygon

end module lm_ext
