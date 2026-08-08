program test_dgeqrf_blocked
implicit none

integer, parameter :: m = 129, n = 129
integer, parameter :: lda = m
integer, parameter :: lwork = 4128

double precision :: a(lda, n), tau(min(m,n)), work(lwork)
integer :: info, i, j
integer :: lda_fixture

external dgeqrf

! Fill A with sequential values in column-major order: 1, 2, 3, ..., m*n
a = reshape([(dble(i), i=1, m*n)], shape(a))

tau = 0.0d0
work = 0.0d0

lda_fixture = lda

! Print parseable output
write(*,'(A)') '===META==='
write(*,'(A,I0)') 'M ', m
write(*,'(A,I0)') 'N ', n
write(*,'(A,I0)') 'LDA ', lda_fixture
write(*,'(A,I0)') 'LWORK ', lwork
write(*,'(A,I0)') 'INFO_IN ', 0

write(*,'(A)') '===A_IN==='
do j = 1, n
    do i = 1, m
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
do j = 1, n
    do i = 1, m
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
