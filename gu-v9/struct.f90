! --------------------------------------------
!
! GU - Geomorphic Units
! 
! Subroutine struct: allow us to create the 
! structure of the drainage basin and the
! connectivity between cells.
!
! --------------------------------------------

subroutine struct

use iso_fortran_env
use kinds
use ShapeFile
use tools
use dbf
use GestoreCampi

implicit none

character(len = 256)			  			:: nomeSHP
integer(i32)				      			:: i, j, id, w, ww, A=0
integer(i32)					  			:: id_curr, id_pnt, id_jun, id_pres
integer(i32)                      			:: pos_node!, out_link
integer(i32)                      			:: cnt_tmp, cnt_node, cnt_link, cnt_pt, cnt_pt_lk, cnt_jun, cnt_in
integer(i64)                      			:: n_pt_el
integer(i32)                      			:: ch_out, id_ch_out, id_pt_out, id_pt_curr
integer(i32)                      			:: n_jun, done
integer(i32), dimension(:), allocatable     :: tmp_jun



cnt_el=0
id_ch_out=0
do while (id_ch_out == 0)
   cnt_el=cnt_el+1
   if (tw_net(cnt_el)%id_ch == ch_main) then
      id_ch_out=1
   end if	  
end do

i=nint(yllcorner-rs_y+N*dy+dy/2)/dy
j=nint((rs_x-xllcorner+dx/2)/dx)
n_pt_el=tw_net(cnt_el)%n_pt
id_pt_curr=tw_net(cnt_el)%id_start 
do cnt_pt=1,n_pt_el-1      
   if (tw_pt(id_pt_curr)%i == i .and. tw_pt(id_pt_curr)%j == j) then
       id_pt_out=id_pt_curr		  
    end if
    id_pt_curr=tw_pt(id_pt_curr)%fldir_ss
end do	

allocate(fifo(tw_pt(id_pt_out)%A_in))

cnt_fifo=1
pos_fifo=1
fifo(1)=id_pt_out
do while (cnt_fifo >= pos_fifo) 
   id_pt_curr=fifo(pos_fifo)   
   tw_pt(id_pt_curr)%id_gu=1
   do cnt_el=1,tw_pt(id_pt_curr)%n_ptin      
	  cnt_fifo=cnt_fifo+1
      fifo(cnt_fifo)=tw_pt(id_pt_curr)%id_ptin(cnt_el)
	end do
	pos_fifo = pos_fifo+1
end do
deallocate(fifo)

do cnt_el = 1, n_net
    if (tw_net(cnt_el)%id_start > 0) then
        if (tw_pt(tw_net(cnt_el)%id_start)%id_gu == 1) then
           tw_net(cnt_el)%id_ch_main=ch_main
	    end if    
	end if 
end do

! creazione delle giunzioni per ogni thalweg
do cnt_el = 1, n_net
	if (tw_net(cnt_el)%id_ch_main == ch_main) then
	! if sotto sostituisce quello sopra GM 2/11/2025 
	! if (tw_pt(tw_net(cnt_el)%id_start)%id_gu == 1) then
		ch_out = tw_net(cnt_el)%id_ch_out
		n_jun = tw_net(ch_out)%n_jun+1
		id_pres=0
		if (n_jun<=1) then
			allocate(tw_net(ch_out)%id_jun_el(n_jun))
		else ! (n_jun>1)
			allocate(tmp_jun(n_jun-1))
			do cnt_tmp = 1, n_jun-1
				tmp_jun(cnt_tmp) = tw_net(ch_out)%id_jun_el(cnt_tmp)
				if (tw_net(ch_out)%id_jun_el(cnt_tmp) == tw_net(cnt_el)%id_ch) id_pres=1
			end do
			if (id_pres == 0) then
				deallocate(tw_net(ch_out)%id_jun_el)
				allocate(tw_net(ch_out)%id_jun_el(n_jun))
				do cnt_tmp = 1, n_jun-1
					tw_net(ch_out)%id_jun_el(cnt_tmp) = tmp_jun(cnt_tmp)
				end do
			end if
			deallocate(tmp_jun)
		end if
		if (id_pres == 0) then
			tw_net(ch_out)%id_jun_el(n_jun) = tw_net(cnt_el)%id_ch
			tw_net(ch_out)%n_jun = n_jun
		end if
	end if ! (tw_net(cnt_el)%id_ch_main == ch_main) 
end do

! creazione della struttura di nodes e links:
cnt_node=0
cnt_link=0
allocate(node(n_net*2)) ! limite superiore numero di nodi nel caso in cui ad ogni nodo convergono solo due link
allocate(link(n_net*2)) ! limite superiore numero di nodi nel caso in cui ad ogni nodo convergono solo due link
do cnt_el=1,n_net   ! contatore su tutti gli elementi della thalweg network
	if (tw_net(cnt_el)%id_ch_main == ch_main) then
	! if sotto sostituisce quello sopra GM 2/11/2025 
	! if (tw_pt(tw_net(cnt_el)%id_start)%id_gu == 1) then
		n_pt_el=tw_net(cnt_el)%n_pt  ! numero punti del ramo della thalweg network
		n_jun=tw_net(cnt_el)%n_jun
		id_curr=tw_net(cnt_el)%id_start
		
		! inizializzazione del link e definizione del nodo di testa
		cnt_link=cnt_link+1
		link(cnt_link)%id_link=cnt_link
		cnt_node=cnt_node+1
		! node(cnt_node)%id_node=id_curr
		node(cnt_node)%id_node=cnt_node
		node(cnt_node)%id_twpt=id_curr
		tw_pt(id_curr)%pos_node=cnt_node
		node(cnt_node)%id_lkout=link(cnt_link)%id_link
		node(cnt_node)%Z=tw_pt( node(cnt_node)%id_twpt )%z
		link(cnt_link)%id_start=cnt_node
		allocate(node(cnt_node)%id_lkin(8))   ! Aggiunto GM 27/01/2025
		allocate(link(cnt_link)%id_pt(n_pt_el))
		cnt_pt_lk=1
		link(cnt_link)%id_pt(cnt_pt_lk)=id_curr
		id_curr=tw_pt(id_curr)%fldir_ss
		! costruzione del/dei link
		do cnt_pt=2,n_pt_el-1
			cnt_pt_lk=cnt_pt_lk+1 
			link(cnt_link)%id_pt(cnt_pt_lk)=id_curr
			if (n_jun /= 0) then
				do cnt_jun=1,tw_net(cnt_el)%n_jun
					id_jun=tw_net(tw_net(cnt_el)%id_jun_el(cnt_jun))%id_end 
					if (id_curr == id_jun) then
						if (tw_pt(id_curr)%pos_node == 0) then ! nuovo elemento di node
							cnt_node=cnt_node+1
							! node(cnt_node)%id_node=id_curr
							node(cnt_node)%id_node=cnt_node							
							node(cnt_node)%id_twpt=id_curr
							node(cnt_node)%Z=tw_pt( node(cnt_node)%id_twpt )%z
							tw_pt(id_curr)%pos_node=cnt_node
							allocate(node(cnt_node)%id_lkin(8))
							node(cnt_node)%n_lkin=1
							node(cnt_node)%id_lkin(node(cnt_node)%n_lkin)=cnt_link
							pos_node=cnt_node
						else ! elemento di node già esistente da aggiornare generato da un tributario
							! aggiungo questo check per evitare che i nodi aggiungano un valore inutilmente quando una giunzione accoglie 2+ links
							if (id_curr /= done) then 
								pos_node=tw_pt(id_curr)%pos_node
								node(pos_node)%n_lkin=node(pos_node)%n_lkin+1
								node(pos_node)%id_lkin(node(pos_node)%n_lkin)=cnt_link
							end if
						end if
						! aggiungo questo check per evitare che i link vengano inizializzati inutilmente quando una giunzione accoglie 2+ links, creando links puntiformi
						if (id_curr /= done) then
							link(cnt_link)%id_end=pos_node
							link(cnt_link)%n_pt=cnt_pt_lk
							! bisogna inizializzare un nuovo link
							cnt_link=cnt_link+1
							link(cnt_link)%id_link=cnt_link
							node(pos_node)%id_lkout=link(cnt_link)%id_link
							link(cnt_link)%id_start=pos_node
							! secondo me qui dobbiamo creare un temporaneo perchè gli da noia nel binario
							allocate(link(cnt_link)%id_pt(n_pt_el))
							cnt_pt_lk=1
							link(cnt_link)%id_pt(cnt_pt_lk)=id_curr
							done=id_jun
						end if
					end if
				end do 	! cnt_jun=1,tw_net(cnt_el)%n_jun
			end if		! if (n_jun /= 0) then
			id_curr=tw_pt(id_curr)%fldir_ss
		end do ! cnt_pt=2,n_pt_el-1
		
		! ultimo nodo di un thalweg
		cnt_pt=n_pt_el
		cnt_pt_lk=cnt_pt_lk+1 
		link(cnt_link)%id_pt(cnt_pt_lk)=id_curr
		if (tw_pt(id_curr)%pos_node == 0) then ! nuovo elemento di node
			cnt_node=cnt_node+1
			! node(cnt_node)%id_node=id_curr
			node(cnt_node)%id_node=cnt_node
			node(cnt_node)%id_twpt=id_curr
			node(cnt_node)%Z=tw_pt( node(cnt_node)%id_twpt )%z
			tw_pt(id_curr)%pos_node=cnt_node
			allocate(node(cnt_node)%id_lkin(8))
			node(cnt_node)%n_lkin=1
			node(cnt_node)%id_lkin(node(cnt_node)%n_lkin)=cnt_link
			pos_node=cnt_node
		else ! elemento di node già esistente da aggiornare generato da un tributario
			pos_node=tw_pt(id_curr)%pos_node
			node(pos_node)%n_lkin=node(pos_node)%n_lkin+1
			node(pos_node)%id_lkin(node(pos_node)%n_lkin)=cnt_link
		end if
		link(cnt_link)%n_pt=cnt_pt_lk
		link(cnt_link)%id_end=pos_node
	end if  ! if (tw_net(cnt_el)%id_ch_main == ch_main)
end do

WRITE(6, *) '- nodes and links structure generation completed.'

n_node=cnt_node
n_link=cnt_link

WRITE(6, *) ''
WRITE(6, *) '- number of nodes detected: ', n_node
WRITE(6, *) '- number of links detected: ', n_link

! Si potrebbe vedere se si riesce ad inserire in un ciclo do sopra per risparmiare un ciclo,
! Ma così sicramente è più chiaro e pulito
do cnt_link=1,n_link
	! Aggiunto 14 Luglio 2025
    if (rs_x > 0.0 .and. rs_y > 0.0) then
        i=nint(yllcorner-rs_y+N*dy+dy/2)/dy
        j=nint((rs_x-xllcorner+dx/2)/dx)		
        ! if ( tw_pt(link(cnt_link)%id_pt(link(cnt_link)%n_pt-1))%i == i .and. tw_pt(link(cnt_link)%id_pt(link(cnt_link)%n_pt-1))%j == j) then
		!     out_link = link(cnt_link)%id_link
		! end if		
		! il ciclo do sotto è stato inserito il 22/10/2025 per ritagliare il bacino alla sezione di interesse rs_x, rs_y
		do cnt_pt_lk=1,link(cnt_link)%n_pt
		    if ( tw_pt(link(cnt_link)%id_pt(cnt_pt_lk))%i == i .and. tw_pt(link(cnt_link)%id_pt(cnt_pt_lk))%j == j) then
                out_link = link(cnt_link)%id_link
				link(cnt_link)%n_pt=cnt_pt_lk
				node(link(cnt_link)%id_end)%id_twpt=tw_pt(link(cnt_link)%id_pt(cnt_pt_lk))%id_pt				
				tw_pt(link(cnt_link)%id_pt(cnt_pt_lk))%pos_node=node(link(cnt_link)%id_end)%id_node
            end if
		end do
	else
		if (node( link(cnt_link)%id_end )%id_lkout == 0) then
			if (tw_pt(link(cnt_link)%id_pt(link(cnt_link)%n_pt-1))%A_in > A) then
				out_link = cnt_link
				A = tw_pt(link(cnt_link)%id_pt(link(cnt_link)%n_pt-1))%A_in
			else
				cycle
			end if
		end if
    end if
end do
WRITE(6,*) '- out_link:                 ', out_link

! calcolo della pendenza di ogni link e correzione delle pendenze inferiori alla soglia impostata
allocate(fifo(n_link))
cnt_fifo=1
pos_fifo=1
fifo(1)=out_link
! fifo(1)=14
! WRITE(6,*) ' '
! WRITE(6,*) ' out_link = ', out_link, fifo(1)
do while (cnt_fifo >= pos_fifo)  
	cnt_link=fifo(pos_fifo)
	if (node( link(cnt_link)%id_end )%Z < 0.0D0) then
		node( link(cnt_link)%id_end )%Z = 0.0D0
	end if
	link(cnt_link)%length=tw_pt( node( link(cnt_link)%id_start )%id_twpt )%dpl-tw_pt( node( link(cnt_link)%id_end )%id_twpt )%dpl
	link(cnt_link)%slope=(node( link(cnt_link)%id_start )%Z-node( link(cnt_link)%id_end )%Z)/link(cnt_link)%length
	! write(6,*) ' '
	! write(6,*) ' id, LENGTH = ', link(cnt_link)%id_link, link(cnt_link)%length
	! write(6,*) ' id, SLOPE = ', link(cnt_link)%id_link, link(cnt_link)%slope
	if (link(cnt_link)%slope < min_slope) then
		link(cnt_link)%slope=min_slope
		write(6,*) ' '
		write(6,*) 'warning link_slope less then ', min_slope, ' at link = ', cnt_link
		write(6,*) 'node, DTM elevation = ', link(cnt_link)%id_start, node( link(cnt_link)%id_start )%Z
		node( link(cnt_link)%id_start )%Z=node( link(cnt_link)%id_end )%Z+min_slope*link(cnt_link)%length
		write(6,*) 'new elevation = ',node( link(cnt_link)%id_start )%Z
	end if 
	if (node( link(cnt_link)%id_start )%n_lkin > 0) then
		do cnt_in = 1,node( link(cnt_link)%id_start )%n_lkin
			cnt_fifo = cnt_fifo+1
			fifo(cnt_fifo) = node( link(cnt_link)%id_start )%id_lkin(cnt_in)
		end do
	end if
	pos_fifo=pos_fifo+1
end do
deallocate(fifo)

end subroutine struct
