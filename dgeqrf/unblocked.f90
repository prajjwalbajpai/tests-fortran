program test_dgeqrf
implicit none

integer, parameter :: m = 3, n = 4
integer, parameter :: lda = m
integer, parameter :: lwork = 4

double precision :: a(lda, n), tau(min(m,n)), work(lwork)
integer :: info, i, j
integer :: lda_fixture

external dgeqrf

! A is provided in column-major order
a = reshape((/ &
    1.0d0, 5.0d0, 9.0d0, &
    2.0d0, 6.0d0, 10.0d0, &
    3.0d0, 7.0d0, 11.0d0, &
    4.0d0, 8.0d0, 12.0d0  &
/), shape(a))

tau = (/ 0.0d0, 0.0d0, 0.0d0 /)
work = (/ 0.0d0, 0.0d0, 0.0d0, 0.0d0 /)

lda_fixture = lda

! Print parseable output
write(*,'(A)') '===META==='
write(*,'(A,I0)') 'M ', m
write(*,'(A,I0)') 'N ', n
write(*,'(A,I0)') 'LDA ', lda_fixture
write(*,'(A,I0)') 'LWORK ', lwork
write(*,'(A,I0)') 'INFO_IN ', 0

write(*,'(A)') '===A_IN==='
do i = 1, m
    do j = 1, n
        write(*,'(ES25.17E3)') a(i,j)
    end do
end do

write(*,'(A)') '===TAU_IN==='
do i = 1, min(m,n)
    write(*,'(ES25.17E3)') tau(i)
end do

write(*,'(A)') '===WORK_IN==='
do i = 1, lwork
    write(*,'(ES25.17E3)') work(i)
end do

call dgeqrf(m, n, a, lda, tau, work, lwork, info)

write(*,'(A)') '===INFO==='
write(*,'(I0)') info

write(*,'(A)') '===A_OUT==='
do i = 1, m
    do j = 1, n
        write(*,'(ES25.17E3)') a(i,j)
    end do
end do

write(*,'(A)') '===TAU_OUT==='
do i = 1, min(m,n)
    write(*,'(ES25.17E3)') tau(i)
end do

write(*,'(A)') '===WORK_OUT==='
do i = 1, lwork
    write(*,'(ES25.17E3)') work(i)
end do

end program
