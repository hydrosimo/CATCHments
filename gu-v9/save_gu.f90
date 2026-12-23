! --------------------------------------------
!
! GU - Geomorphic Units
! 
! Subroutine save_gu: saving process of:
! 
! - node.shp
! - link.shp
! - node.bin
! - link.bin
! - thalweg_pnt_gu.bin  
!
! --------------------------------------------

subroutine save_gu

use iso_fortran_env
use kinds
use tools
use ShapeFile
use dbf
use GestoreCampi

implicit none

character(len = 256)			  			:: nomeSHP
integer(i32)				      			:: i, j, cnt, id, w, ww, ww_nd, www_lk
type(PolyLine)			          			:: pp
type(DBFfile)				      			:: db_main

! ------------------------------  SAVING RESULTS  -----------------------------------

! Creating .shp files:
! node_points:
WRITE(6, *) ''
WRITE(6, *) '- saving node.shp'
ww_nd=0
nomeSHP = 'node'
call IniziaScrittura(nomeSHP, 1)
call ResetCampi()
call SetCampo('id_node','N',15, 0)
call SetCampo('id_twpt','N',15, 0)
call SetCampo('n_lkin','N',15, 0)
call SetCampo('id_lkout','N',15, 0)
call SetCampo('Z','F',15,2)
call SetCampo('A','F',15,2)
if (.not. CreaFileDb(trim(nomeSHP)//".dbf") ) STOP "Fallito creadb"
call InitDbf(trim(nomeSHP)//".dbf", db_main, ConsentiScrittura= .true.)
do w = 1, n_node	
	if (node(w)%id_lkout > 0) then
		i=tw_pt(node(w)%id_twpt)%i
		j=tw_pt(node(w)%id_twpt)%j
		allocate(pp%Points(1))
		pp%Points(1)%x=xllcorner+(j*dx)-dx/2
		pp%Points(1)%y=yllcorner+((N-i)*dy)+(dy/2)
		pp%ShapeType = 1
		pp%numPoints = 1
		call ScriviPolyline(pp)
		call Add_Record(db_main)
		call Set_Field(db_main, 'id_node', node(w)%id_node)
		call Set_Field(db_main, 'id_twpt', node(w)%id_twpt)
		call Set_Field(db_main, 'n_lkin', node(w)%n_lkin)
		call Set_Field(db_main, 'id_lkout', node(w)%id_lkout)
		call Set_Field(db_main,'Z',node(w)%Z)  
		call Set_Field(db_main,'A',node(w)%A(node(w)%dim_dac)*dx*dy)
		call Scrivi_Record(db_main)
		deallocate(pp%Points)
		ww_nd = ww_nd+1				
	else 	! Aggiunto GM 30/10/2025 per evitsre che il nodo di chiusura finisse in fondo e non ci fosse corrispondenza
	        ! tra id_node e posizione nel vettore node. Prima era fuori dal ciclo DO e veniva scritto per ultimo				
        if (w == link(out_link)%id_end) then
           ! scrittura del nodo finale del link di chiusura del bacino
           i=tw_pt(node(w)%id_twpt)%i
           j=tw_pt(node(w)%id_twpt)%j
           allocate(pp%Points(1))
           pp%Points(1)%x=xllcorner+(j*dx)-dx/2
           pp%Points(1)%y=yllcorner+((N-i)*dy)+(dy/2)
           pp%ShapeType = 1
           pp%numPoints = 1
           ! SP 8/8/2025
           ! é necessario perchè stiamo partendo da un altro punto che durante la costruzione dei link nemmeno conoscevamo.
           ! ora bisogna ribattezzarlo.
           node(w)%n_lkin = 1
           node(w)%id_lkout = 0
           call ScriviPolyline(pp)
           call Add_Record(db_main)
           call Set_Field(db_main, 'id_node', node(w)%id_node)
           call Set_Field(db_main, 'id_twpt', node(w)%id_twpt)
           call Set_Field(db_main, 'n_lkin', node(w)%n_lkin)
           call Set_Field(db_main, 'id_lkout', node(w)%id_lkout)
           call Set_Field(db_main,'Z',node(w)%Z)  
           call Set_Field(db_main,'A',node(w)%A(node(w)%dim_dac)*dx*dy)
           call Scrivi_Record(db_main)
           deallocate(pp%Points)
	    end if
	end if	
end do
call ChiudiScrittura()
call CloseDbf(db_main)
ww_nd=ww_nd+1

! link_net:
WRITE(6, *) ''
WRITE(6, *) '- saving link.shp'
www_lk=0
nomeSHP  = 'link'
call IniziaScrittura(nomeSHP, 3) 
call ResetCampi()
call SetCampo('id_link','N',15, 0)
call SetCampo('n_pt','N',15, 0)
call SetCampo('id_start','N',15, 0)
call SetCampo('id_end','N',15, 0)
call SetCampo('length','F',15,2)
call SetCampo('slope','F',15,2)
call SetCampo('A','F',15,2)
if (.not. CreaFileDb(trim(nomeSHP)//".dbf") ) STOP "Fallito creadb"
call InitDbf(trim(nomeSHP)//".dbf", db_main, ConsentiScrittura= .true.)
do w = 1, n_link   ! because cnt is the number of nodes, so cnt-1 is the number of link (vd. iPad p.55)
	allocate(pp%Points(link(w)%n_pt))
	do ww = 1, link(w)%n_pt
		i=tw_pt(link(w)%id_pt(ww))%i
		j=tw_pt(link(w)%id_pt(ww))%j
		pp%Points(ww)%x=xllcorner+(j*dx)-dx/2
		pp%Points(ww)%y=yllcorner+((N-i)*dy)+dy/2
	end do
	pp%ShapeType = 3
	pp%numPoints = link(w)%n_pt
	call Add_Record(db_main)       
	call Set_Field(db_main, 'id_link', link(w)%id_link)
	call Set_Field(db_main, 'n_pt', link(w)%n_pt)
	call Set_Field(db_main, 'id_start', link(w)%id_start) 
	call Set_Field(db_main, 'id_end', link(w)%id_end) 
	call Set_Field(db_main, 'length', link(w)%length)
	call Set_Field(db_main, 'slope', link(w)%slope)
	call Set_Field(db_main,'A',link(w)%A(link(w)%dim_dac)*dx*dy) 
	call Scrivi_Record(db_main)
	call ScriviPolyline(pp)
	www_lk = www_lk+1	
end do
call ChiudiScrittura()
call CloseDbf(db_main)
deallocate(pp%Points)


! creating binary files
! tw_pt:

write(6, *) ''
write(output_unit, '(a)')      ' --------------  BINARY SAVING  --------------'
write(output_unit, *) '- saving binary thalweg_pnt_gu'
open(unit=42, file='thalweg_pnt_gu.bin', access='stream', status='replace', form='unformatted', action='write')

cnt_perc=10
step=10
do cnt_el = 1, n_pt
	write(42) tw_pt(cnt_el)%pos_node 
	write(42) tw_pt(cnt_el)%n_ptin
	if (tw_pt(cnt_el)%n_ptin > 0) then
		write(42) tw_pt(cnt_el)%id_ptin
	end if  		
		
    select case(tw_pt(cnt_el)%id_gu)
    	case (:-1)   ! if (tw_pt(cnt_el)%id_gu < 0) then    
            write(42) tw_pt(cnt_el)%id_gu
	    case (1:)   ! elseif (tw_pt(cnt_el)%id_gu > 0) then
			if (node(tw_pt(tw_pt(cnt_el)%id_gu)%pos_node)%id_lkout > 0) then
				write(42) node(tw_pt(tw_pt(cnt_el)%id_gu)%pos_node)%id_node
            else
		        write(42) 0
			end if
		case default
			write(42) 0    ! punti non compresi nel bacino di interesse
    end select

	perc=real(cnt_el)/real(n_pt)
	if (floor(perc*100) >= cnt_perc) then   
		write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
	cnt_perc=cnt_perc+step       
	end if 
end do
close(42)


! ATTENZIONE:

! Poichè in tw_net sono cambiate molte variabili non possiamo sovrascrivere il binario con la stessa 
! organizzazione come fatto sopra in tw_pt.
! Per questo motivo non salviamo tw_net in uscita da gmu.
! Nel caso in cui si voglia avere l'output di tw_net aggiornato da gmu si potrebbe salvare un binario
! integrativo con le nuove variabili e contestualmente si potrebbe fare la stessa cosa con tw_pt.


! node:
WRITE(6, *) ''
WRITE(6, *) '- saving binary node'
open(unit=101, file='node.bin', access='stream', status='replace', form='unformatted', action='write')
! write(101) int(n_node,8)
write(101) int(ww_nd,8)

cnt_perc=10
step=10
do cnt_el = 1, n_node
! forse qui dovrei mettere n_node-1 perchè n_node è il totale e l'ultimo nodo lo inserisce dopo
! if (node(cnt_el)%id_lkout > 0) then
    if (node( node(cnt_el)%id_node )%id_lkout > 0) then
	    write(101) int(node( node(cnt_el)%id_node )%id_node,8)
	    write(101) int(node( node(cnt_el)%id_node )%id_twpt,8)
	    write(101) int(node( node(cnt_el)%id_node )%n_lkin,8)
	    if (node( node(cnt_el)%id_node )%n_lkin > 0) then
		    write(101) int(node( node(cnt_el)%id_node )%id_lkin(1:node( node(cnt_el)%id_node )%n_lkin),8)
	    end if
	    write(101) int(node( node(cnt_el)%id_node )%id_lkout,8)
        write(101) real(node( node(cnt_el)%id_node )%Z,8)
        write(101) int(node( node(cnt_el)%id_node )%dim_dac,8)
        write(101) int(node( node(cnt_el)%id_node )%d,8)
        write(101) int(node( node(cnt_el)%id_node )%A,8)
        
        perc=real(cnt_el)/real(n_node)
        if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
        end if
	else 	! Aggiunto GM 25/11/2025 per evitsre che il nodo di chiusura finisse in fondo e non ci fosse corrispondenza
	        ! tra id_node e posizione nel vettore node. Prima era fuori dal ciclo DO e veniva scritto per ultimo
        ! if (cnt_el == link(out_link)%id_end) then     ! dovrebbe funzioare anche questo come nella scrittura dello shape
		if (cnt_el == link(link(out_link)%id_link)%id_end) then
           ! scrittura del nodo finale del link di chiusura del bacino
           write(101) int(node( node(cnt_el)%id_node )%id_node,8)
           write(101) int(node( node(cnt_el)%id_node )%id_twpt,8)
           write(101) int(node( node(cnt_el)%id_node )%n_lkin,8)
           if (node( node(cnt_el)%id_node )%n_lkin > 0) then
	          write(101) int(node( node(cnt_el)%id_node )%id_lkin(1:node( node(cnt_el)%id_node )%n_lkin),8)
           end if
           write(101) int(node( node(cnt_el)%id_node )%id_lkout,8)
           write(101) real(node( node(cnt_el)%id_node )%Z,8)
           write(101) int(node( node(cnt_el)%id_node )%dim_dac,8)
           write(101) int(node( node(cnt_el)%id_node )%d,8)
           write(101) int(node( node(cnt_el)%id_node )%A,8)
		end if 
    end if
end do


close(101)

! link:
WRITE(6, *) ''
WRITE(6, *) '- saving binary links'
open(unit=16, file='link.bin', access='stream', status='replace', form='unformatted', action='write')
! write(16) int(n_link,8)
write(16) int(www_lk,8)

cnt_perc=10
step=10
do cnt_el = 1, n_link
	write(16) int(link( link(cnt_el)%id_link )%id_link,8)
	write(16) int(link( link(cnt_el)%id_link )%n_pt,8)
	write(16) int(link( link(cnt_el)%id_link )%id_pt(1:link( link(cnt_el)%id_link )%n_pt),8)  ! attenzione qui, id_pt è stato allocato per una grandezza > n_pt quindi bisogna vincolare la scrittura sul binario
	write(16) int(link( link(cnt_el)%id_link )%id_start,8)
	write(16) int(link( link(cnt_el)%id_link )%id_end,8)
    write(16) real(link( link(cnt_el)%id_link )%length,8)
    write(16) real(link( link(cnt_el)%id_link )%slope,8)
    write(16) int(link( link(cnt_el)%id_link )%dim_dac,8)
    write(16) int(link( link(cnt_el)%id_link )%d,8)
    write(16) int(link( link(cnt_el)%id_link )%A,8)
       
    perc=real(cnt_el)/real(n_link)
    if (floor(perc*100) >= cnt_perc) then   
        write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
        cnt_perc=cnt_perc+step       
    end if	
end do
close(16)

end subroutine save_gu