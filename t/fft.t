use strict;
use warnings;
use PDL;
use PDL::FFT;
use Test::More;
use Test::Exception;
use Test::PDL -atol => 0.01, -require_equal_types => 0;
use Config;

foreach my $type(double,float,cdouble,cfloat){
  my $pa = pdl($type,1,-1,1,-1);
  my $pb = zeroes($type,$pa->dims);
  fft($pa,$pb);
  is_pdl $pa, pdl($type,0,0,4,0), "fft for type $type";
  ifft($pa,$pb);
  is_pdl $pa, pdl($type,1,-1,1,-1), "ifft for type $type";
}

sub test_fft {
  my ($L) = @_;
  my $x = sin(sequence(float,$L)*float(0.37));
  my ($re,$im) = ($x->copy,zeroes(float,$L));
  eval { fft($re,$im) };
}
{
test_fft(52488);
is $@, '', 'no error with 52488=11 factors';
}

{
  my $in = (sequence(long, 16) + 1) * 99;
  is_pdl factors_count($in), long('3 4 4 4 4 5 4 5 5 5 4 5 4 5 5 5'), 'right factor counts';
  is_pdl my $got = factorise($in), long('
    3 11 3 1 1; 3 2 11 3 1; 3 3 11 3 1; 3 4 11 3 1; 3 5 11 3 1; 3 2 3 11 3;
    3 7 11 3 1; 3 4 2 11 3; 3 3 11 3 3; 3 2 5 11 3; 3 11 11 3 1; 3 4 3 11 3;
    3 11 13 3 1; 3 2 7 11 3; 3 3 5 11 3; 4 3 11 3 4
  '), 'right factor values';
  is_pdl $got->prodover, $in, 'factor roundtrip';
  eval { PDL::_factorise_int(long(8), PDL->null, 1) };
  like $@, qr/factorise exceeded buffer/;
}

eval { long(0)->factorise };
like $@, qr/can't factorise/;
is_pdl long($_)->factorise, indx([[$_]]), 'fast return works' for 1..5;
is_pdl long(6)->factorise, indx([[2,3]]), 'non-fast return works';
is_pdl long(48)->factorise, indx([[4,3,4]]), 'palindrome works';
is_pdl longlong(0x8000000B)->factorise->prodover, indx([0x8000000B]), 'no 32-bit overflow' if $Config{ptrsize} == 8;

my $pa = rfits("lib/PDL/Demos/m51.fits");

{
my $pb = $pa->copy;
my $pc = $pb->zeroes;
my $pd=czip($pb, $pc);
fft($pd);
ifft($pd);
is_pdl $pd->im, $pb->zeroes, "fft zeroes using complex ndarrays";
fft($pb,$pc);
ifft($pb,$pc);
is_pdl $pc, $pb->zeroes, "fft zeroes";
is_pdl $pb, $pa, "original image recovered";
}

{
    my $x     = xvals( 10, 10 ) + yvals( 10, 10 ) * 10;
    my $index = cat( 3 + xvals( 5, 5 ) * 0.25, 7 + yvals( 5, 5 ) * 0.25 )
      ->reorder( 2, 0, 1 );
    is_pdl $x->interpND($index, {method=>'f'})->slice('0:-1:4,0:-1:4'), pdl('73 74; 83 84'), 'interpND fft gives the data at the data points';
    $x = sequence(8,5);
    my ($tx, $ty) = map $_->[0] * atan2(0,-1) * 2 / $_->[1], [$x->xvals,8], [$x->yvals,5];
    my $f = sub { 2 + sin($_[0]) - cos(3*$_[0]) + cos($_[0] - 2*$_[1]) };
    $index = pdl('1.25 3.5; 6.75 0.1; 7.5 4.5');
    my @i = map $index->slice("($_)") * atan2(0,-1) * 2 / (8,5)[$_], 0, 1;
    my $stash = [];
    is_pdl $f->($tx,$ty)->interpND($index, {method=>'f', fft=>$stash}), $f->(@i), 'interpND fft between the data points';
    is_pdl $x->interpND($index, {method=>'f', fft=>$stash}), $f->(@i), 'interpND fft with stashed FFT';
}

{
my $pb = $pa->copy;
my $pc = $pb->zeroes;
my $pd=czip($pb, $pc);
fftnd($pb,$pc); ifftnd($pb,$pc);
is_pdl $pc, $pb->zeroes, "fftnd zeroes";
is_pdl $pb, $pa, "fftnd real image";
fftnd($pd); ifftnd($pd);
is_pdl $pd, $pb, "fftnd native complex image with imag zeroes";
}

{
my $pb = $pa->slice("1:35,1:69")->sever;
my $pc = $pb->copy; fftnd($pb,$pc); ifftnd($pb,$pc);
is_pdl $pc, $pb, "fftnd real and imaginary";
is_pdl $pb, $pa->slice("1:35,1:69"), "fftnd original restored";
}

{
my $pb = $pa->copy;
# Test real ffts
realfft($pb);
realifft($pb);
is_pdl $pb, $pa, "realfft";
my $pc = sin(sequence(10000)); # capturing what broke PDL::DSP::Windows
realfft(my $pd = $pc->copy);
realifft($pd);
is_pdl $pd, $pc, "realfft 10k elements";
}

# Test that errors are properly caught
throws_ok {fft(sequence(10))}
qr/Did you forget/, 'fft offers helpful message when only one argument is supplied'; #16

throws_ok {ifft(sequence(10))}
qr/Did you forget/, 'ifft offers helpful message when only one argument is supplied'; #17

done_testing;
