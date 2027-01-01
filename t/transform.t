use strict;
use warnings;
use PDL::LiteF;
use PDL::Transform;
use PDL::Transform::Cartography; # raster2fits helps limit mem consumption
use PDL::Constants qw(PI);
use Test::More;
use Test::PDL;
use Test::Exception;

{
  ##############################
  ##############################
  # Test basic transformation
  my $t = t_linear(scale=>[2]);
  is_deeply [@$t{qw(idim odim)}],[1,1], "t_linear can make a 1-d transform";

  my $pa = sequence(2,2)+1;
  is_pdl $pa->apply($t), pdl( [2, 2], [6, 4] ), "1-d apply on a collection of vectors ignors higher dim";

  my $t2 = t_linear(scale=>[2,3]);
  is_deeply [@$t2{qw(idim odim)}],[2,2], "t_linear can make a 2-d transform";
  is_pdl $pa->apply($t2), my $exp = pdl( [2, 6], [6, 12] ), "2-d apply treats the higher dim";
  is_pdl $pa->apply(t_scale([2,3])), $exp, "t_scale works";
  is_pdl pdl(2,3)->invert($t2), pdl(1,1), "invert works";
  is_pdl pdl(2,3)->apply(t_inverse($t2)), pdl(1,1), "t_inverse works";
  my $t_off = t_offset([6,7]);
  is_pdl pdl(2,3)->apply($t_off), pdl(8,10), "t_offset works";
  is_pdl pdl(2,3)->apply(t_wrap($t_off, $t2)), pdl(5,16/3), "t_wrap works";
  is_pdl pdl(-2,3)->apply(t_quadratic(s=>1)), pdl(-3,6), "t_quadratic works";
  is_pdl pdl(-3,6)->invert(t_quadratic(s=>1)), pdl(-2,3), "t_quadratic inv";
  is_pdl pdl(-2,3)->apply(t_cubic(s=>1)), pdl(-5,15), "t_cubic works";
  is_pdl pdl(-5,15)->invert(t_cubic(s=>1)), pdl(-2,3), "t_cubic inv";
  is_pdl pdl(-2,3)->apply(t_quartic(s=>1)), pdl(-9,42), "t_quartic works";
  is_pdl pdl(-9,42)->invert(t_quartic(s=>1)), pdl(-2,3), "t_quartic inv";
  is_pdl pdl(-3,4)->apply(t_radial()), pdl(4.068887,5), "t_radial works";
  is_pdl pdl(4.068887,5)->invert(t_radial()), pdl(-3,4), {test_name=>"t_radial inv",rtol=>1e-5};

  my $t_points = pdl('[0 0; 1 0] [1 0; 2 1] [0 1; -1 3] [1 1; 0 4]'); # xy,io,npoints
  my $t_proj = t_projective(p=>$t_points);
  is_pdl +(my $p_in = pdl('0.5 0; 1 0.5; 0.5 1; 0 0.5'))->apply($t_proj), my $p_out = pdl('1.5 0.5; 1 2.5; -0.5 3.5; 0 1.5'), 't_projective works';
  is_pdl $p_out->invert($t_proj), $p_in, 't_projective inv';
  $t_proj = t_projective(
    src => my $src2 = $t_points->slice(",(0)"),
    dst => my $dst2 = $t_points->slice(",(1)"),
  );
  my ($A_2) = PDL::Transform::construct_DLT($src2, $dst2);
  is_pdl $A_2, pdl('
    -1 -1 1 0 0 0  0.365966  0.365966 -0.365966;
    0 0 0 -1 -1 1 -1.463864 -1.463864  1.463864;
    1 -1 1 0 0 0  -1.097898  1.097898 -1.097898;
    0 0 0 1 -1 1   0.731932 -0.731932  0.731932;
    -1 1 1 0 0 0  -1.097898  1.097898  1.097898;
    0 0 0 -1 1 1   0.731932 -0.731932 -0.731932;
    1 1 1 0 0 0    0.365966  0.365966  0.365966;
    0 0 0 1 1 1   -1.463864 -1.463864 -1.463864
  '), 'right design matrix';
  $t_proj = t_projective(
    m => pdl('-500 0 500 0; 0 500 500 0; 0 0 1 0'),
  );
  is_pdl $t_proj->apply(my $in32 = pdl('0 -1 -1; 4 2 -10')), my $out32 = pdl('500 1000; 700 400'), 'project perspective 3->2 with matrix';
  $t_proj = t_projective(
    src => my $src32perspective = pdl('1 1 1; -1 1 1; -1 -1 1; 1 -1 1; 2 2 2; -2 -2 2'),
    dst => my $dst32perspective = pdl('0 1000; 1000 1000; 1000 0; 0 0; 0 1000; 1000 0'),
  );
  is_pdl $t_proj->apply($in32), $out32, 'project perspective 3->2 with src/dst';
  $t_proj = t_projective(
    src => my $src3 = pdl('0 0 0; 1 0 0;  0 1 0; 1 1 0; 0 0 1'),
    dst => my $dst3 = pdl('1 0 0; 2 1 0; -1 3 0; 0 4 0; 1 0 1'),
  );
  is_pdl +($p_in = pdl('
    0.5 0 0; 1 0.5 0; 0.5 1 0; 0 0.5 0
  '))->apply($t_proj), $p_out = pdl('
    1.5 0.5 0; 1 2.5 0; -0.5 3.5 0; 0 1.5 0
  '), 'project 3->3 with src/dst';
  is_pdl $p_out->invert($t_proj), $p_in, 'invert 3->3 with src/dst';
  $t_proj = t_projective(
    # near top-left, near top-right, near bottom-left near bottom-right
    #   far middle, far mid-right
    src => my $src32 = pdl('-1  1 -1; 1  1 -1; -1 -1 -1; 1 -1 -1; 0 0 1; 1 0 1'),
    dst => my $dst32 = pdl('0 0; 1000 0; 0 1000; 1000 1000; 500 500; 1000 500'),
  );
  is_pdl $t_proj->apply($src32), $dst32, {test_name=>'project ortho 3->2 with src/dst', atol=>10};

  # y gets log scale, from example
  my $lookup = 4 * xvals(5,5)->cat(10**(yvals(5,5)/(100/4)) * 4/10**2.55);
  my $t_l = t_lookup($lookup,{scale=>1/4.0});
  is_pdl pdl(3,10)->apply($t_l), pdl(3,0.056830), "t_lookup works";
  is_pdl pdl(3,0.056830)->invert($t_l), pdl(3,10), {test_name=>"t_lookup inv",rtol=>1e-2};

  my $t_c = t_code(sub { $_[0]+3 }, sub { $_[0]-3 });
  is_pdl pdl(3,10)->apply($t_c), pdl(6,13), "t_code works";
  is_pdl pdl(6,13)->invert($t_c), pdl(3,10), "t_code inv";

  my $t3 = t_rot([45,45,45]);
  is_pdl PDL::MatrixOps::identity(3)->apply($t3), pdl(<<'EOF'), 't_rot works';
0.5 -0.14644661 0.85355339; 0.5 0.85355339 -0.14644661; -0.70710678 0.5 0.5
EOF
  my $t4 = t_linear(scale=>[2], idim=>2, odim=>2, iunit=>[('metres')x2], ounit=>[('radii')x2]);
  isnt $t4->{$_}, undef, "$_ in object" for qw(idim odim iunit ounit);
  my $t5 = t_linear(scale=>[0.5], idim=>2, odim=>2, iunit=>[('radii')x2], ounit=>[('half-radii')x2]) x $t4;
  is_deeply $t5->{iunit}, [('metres')x2], 'compose right iunit';
  is_deeply $t5->{ounit}, [('half-radii')x2], 'compose right ounit';
}

{
	##############################
	# Simple testing of the map autoscaling
	my $pa = sequence(5,5);

	# Identity transformation should be an expensive no-op
	# (autoscaled correctly)
	is_pdl $pa->map(t_identity()), $pa;

	# Identity transformation on pixels should be a slightly less expensive
	# no-op (no autoscaling)
	is_pdl $pa->map(t_identity,{pix=>1}), $pa;

	# Scaling by 2 and then autoscaling should be an expensive no-op
	# (scaled, then autoscaled back down)
	is_pdl $pa->map(t_scale(2)), $pa;

	# Scaling by 2 in pixel coordinates should actually scale the image
	is_pdl $pa->map(t_scale(2),{pix=>1}), $pa*0.5;
}

##############################
# diab jerius' t_scale crash
# (this is due to a problem with inplace flag handling in PDL <= 2.6; transform works around it)
lives_ok {
  my $pa = pdl(49,49);
  my $t = t_linear({scale=>pdl([1,3]), offset=>pdl([12,8])});
  is_pdl $pa->apply($t), my $exp = pdl(61, 171);
  is_pdl $pa, pdl(49,49);
  $pa->inplace->apply($t);
  is_pdl $pa, $exp;
};

##############################
# bad value handling...
{
	my $pa = sequence(5,5);
	my $t1 = t_linear(pre=>[1.5,2]);
	my $t2 = t_linear(pre=>[1,2]);
	$pa->badflag(1);
	my $exp = pdl 'BAD BAD BAD BAD BAD; BAD BAD BAD BAD BAD; BAD BAD 0.5 1.5 2.5; BAD BAD 5.5 6.5 7.5; BAD BAD 10.5 11.5 12.5';
	is_pdl $pa->map($t1,{pix=>1,method=>'l'}), $exp, "Bad values happen";
	my $exp2 = pdl 'BAD BAD BAD BAD BAD; BAD BAD BAD BAD BAD; BAD 0 0.5 1.5 2.5; BAD 5 5.5 6.5 7.5; BAD 10 10.5 11.5 12.5';
	is_pdl $pa->map($t1,{pix=>1,method=>'h'}), $exp2, "Bad values happen with 'h' method";
}

{
	my $m51 = raster2fits(sequence(long, 10, 10), @PDL::Transform::Cartography::PLATE_CARREE);
	is_pdl $m51->map(t_identity,{method=>'s'}), $m51; #SHOULD be a no-op
	is_pdl my $m51map = $m51->map(t_identity, $m51->hdr,{method=>'s'}), $m51, 'map works with FITS hashref';
	is_pdl pdl(0,0)->apply(t_fits($m51)), pdl(0,0)->apply(t_fits($m51map));
}

########################################
########################################
###
### Give map a workout...

{
	##############################
	# Basic testing of resampling methods

	my $pa = rvals(7,7) == 0;

	is_pdl $pa->match($pa,{method=>'s'}), $pa, "self-match with 's' method is a no-op";
	is_pdl $pa->match($pa,{method=>'l'}), $pa, "self-match with 'l' method is an approximate no-op";
	is_pdl $pa->match($pa,{method=>'h'}), $pa, "self-match with hanning method is an approximate no-op";

	{
		my $b0 = zeroes($pa);
		$b0->slice([2,4],[2,4]) .= pdl([[0.0625,0.125,0.0625],[0.125,0.25,0.125],[0.0625,0.125,0.0625]]);
		is_pdl $pa->match($pa,{method=>'h',blur=>2}), $b0, "self-match with hanning method and blur of 2 blurs right";
	}

	{
		my $pb = $pa->match($pa,{method=>'g'});
		my $b0 = zeroes($pa)-9;
		my $bc = pdl([-9,-3.3658615,-2.7638017],[-3.3658615,-1.5608028,-0.95874296],[-2.7638017,-0.95874296,-0.35668313]);
		$b0->slice([1,3],[1,3]) .= $bc;
		$b0->slice([5,3],[1,3]) .= $bc;
		$b0->slice([1,5],[5,4]) .= $b0->slice([1,5],[1,2]);
		is_pdl $pb->clip(1e-9)->log10, $b0, "self-match with Gaussian method gives understood blur";
	}

	{
		my $t = t_linear(pre=>[0.5,1]);
		{
			my $pb = $pa->map($t,{method=>'s',pix=>1});
			is_pdl scalar $pb->whichND, indx([[3,4]]),'right boolean';
			is_pdl $pb->slice(3,4), pdl([[1]]), 'offset with sample is a simple offset';
		}

		{
			my $pb = $pa->map($t,{method=>'l',pix=>1});
			is_pdl scalar $pb->whichND, indx([[3,4],[4,4]]),'right boolean';
			is_pdl $pb->slice([3,4],4), pdl([[0.5,0.5]]), 'offset with linear interpolation does the right thing';
		}

		{
			my $pb = $pa->map($t,{method=>'h',pix=>1});
			is_pdl scalar $pb->whichND, indx([[3,4],[4,4]]), 'right boolean';
			is_pdl $pb->slice([3,4],4), pdl([[0.5,0.5]]), 'offset with hanning interpolation does the right thing';
		}
	}

	{
	    ##############################
	    #check that no resampling methods produce segfaults for transformations
	    #was segfaulting on 'g' only
	    use PDL::Transform::Cartography;
	    my $m51 = raster2fits(sequence(long, 10, 10), @PDL::Transform::Cartography::PLATE_CARREE);
	    my $tp = t_perspective(r0=>200,iu=>'arcmin',origin=>[-10,3]);
	    foreach my $method(qw/s l c h g j H G/){ #f doesn't work so well on images this big
		lives_ok {$m51->map(!$tp,{nofits=>1,method=>$method})} "no map segfault m=>$method";
	    }
	}

}

{
use PDL::Transform::Cartography;
my $pa = raster2fits(sequence(byte, 10, 10), @PDL::Transform::Cartography::PLATE_CARREE);
eval { $pa->match([100,100]) };
is $@, '', 't_fits invertible';

is earth_coast()->nbad, 0, 'earth_coast no BAD';

my $in = pdl '[178.5 63.1 NaN; NaN NaN 0; 178.5 63.1 1; 179 63.2 1; 179.6 63.3 1; -179.8 65 1; -179.5 65.1 0]';
my $exp = pdl '[178.5 63.1 0; 1000 1000 0; 178.5 63.1 1; 179 63.2 1; 179.6 63.3 0; -179.8 65 1; -179.5 65.1 0]';
my @cl_tests = (
  [sub {clean_lines($in,{fn=>0})}, 'l'],
  [sub {clean_lines((map $in->slice($_), qw(0:1 (2))),{fn=>0})}, 'l p'],
  [sub {clean_lines((map $in->slice($_), qw(0:1 (2))), 0.1,{fn=>0})}, 'l p t'],
  [sub {clean_lines($in, 0.1,{fn=>0})}, 'lp t']
);
for (['', sub {}], ["broadcast ", sub {
  $_ = $_->dummy(2,2)->copy, $_->slice('0:1,,1')->where($_->slice('0:1,,1') < 500) += 2 for $in, $exp;
}]) {
  my ($prefix, $mod) = @$_;
  $mod->();
  is_pdl $_->[0]()->setnantobad->setbadtoval(1000), $exp, "${prefix}scalar $_->[1]" for @cl_tests;
  is_pdl +($_->[0]())[0]->setnantobad->setbadtoval(1000), $exp->slice('0:1'), "${prefix}listl $_->[1]" for @cl_tests;
  is_pdl +($_->[0]())[1]->setnantobad->setbadtoval(1000), $exp->slice('(2)'), "${prefix}listp $_->[1]" for @cl_tests;
}
$in = pdl '[178.5 63.1 1; 179 62 1; 178.8 63.1 1; 179 64.2 1; 179.2 63.7 1; 179.3 65 1; 179.4 63 1; 179.6 63.3 1; 179.8 65 1; 179.5 65.3 0]';
$exp = pdl '[179 64.2 1; 179.2 63.7 0; 179.4 63 1; 179.6 63.3 0]';
my $or = [[178.9,179.7], [62.8,64.5]];
is_pdl scalar $in->clean_lines(1.1,{or=>$or}), $exp, "scalar orange";
$in = pdl '[178.5 63.1 1; NaN NaN 0; 178.5 63.1 1; 179 63.2 0]';
$exp = pdl '[178.5 63.1 0; 178.5 63.1 1; 179 63.2 0]';
is_pdl scalar $in->clean_lines(1.1), $exp, "with filter_nan (default)";
}

{
##############################
# Test boundary conditions
my $pa = sequence(5,5);

{
my $pb = $pa->match([10,10],{pix=>1,method=>'s'});
is_pdl $pb->slice([0,4],[0,4]), $pa;
is_pdl $pb->slice([5,9]), zeroes(5,10);
is_pdl $pb->slice('x',[5,9]), zeroes(10,5), "truncation boundary condition works";
}

{
my $pb = $pa->match([10,10],{pix=>1,method=>'h'});
is_pdl $pb->slice([0,4],[0,4]), $pa;
is_pdl $pb->slice([5,9]), zeroes(5,10);
is_pdl $pb->slice('x',[5,9]), zeroes(10,5), "truncation boundary condition works for jacobian methods";
}

{
my $pb = $pa->match([10,10],{pix=>1,method=>'s',bound=>'mp'});
is_pdl $pb->slice([0,4],[0,4]), $pa;
is_pdl $pb->slice([9,5]), $pb->slice([0,4]);
is_pdl $pb->slice('x',[5,9]), $pb->slice('x',[0,4]), "periodic and mirror boundary conditions work";
}

{
my $pb = $pa->match([10,10],{pix=>1,method=>'h',bound=>'mp'});
is_pdl $pb->slice([0,4],[0,4]), $pa;
is_pdl $pb->slice([9,5]), $pb->slice([0,4]);
is_pdl $pb->slice('x',[5,9]), $pb->slice('x',[0,4]), "periodic and mirror boundary conditions work for jacobian methods";
}
}

sub test_carto {
  my ($tx, $in, $exp, $post) = @_;
  local $Test::Builder::Level = $Test::Builder::Level + 1;
  $post ||= sub { $_[0] };
  is_pdl $post->($tx->apply($in)), $post->($exp), {atol=>7e-3, test_name=>"forward $tx"};
  is_pdl $post->($tx->invert($exp)), $post->($in), {atol=>7e-3, test_name=>"inverse $tx"};
}
{
local $PDL::doubleformat = "%10.4g";
my $lonlatrad = allaxislinvals(double, pdl(-PI(),-PI()/2), pdl(PI,PI/2), 3,3)->append(1);
test_carto(t_spherical(), pdl('
  [0 0 -1; 0 0 -1; 0 0 -1]
  [-1 0 0; 1 0 0; -1 0 0]
  [0 0 1; 0 0 1; 0 0 1]
'), $lonlatrad, sub {sin($_[0])});
test_carto(t_perspective(), sequence(2,3), pdl('
  0 0.99979696; 1.9929099 2.9927074; 3.9568835 4.9627286
'));
my $lonlat = allaxislinvals(double, pdl(-PI(),-PI()/2), pdl(PI,PI/2), 3,3);
test_carto(t_aitoff(), $lonlat, pdl('
  [-0.054817 -0.027429; 0 -0.027415; 0.054817 -0.027429]
  [-0.054831 0; 0 0; 0.054831 0]
  [-0.054817 0.027429; 0 0.027415; 0.054817 0.027429]
'));
my $conic_slice = allaxislinvals(double, pdl(-PI(),-PI()/2), pdl(PI/6,PI/4), 3,3);
test_carto(t_albers(), $conic_slice, pdl('
  [-0.0645 -0.02237; -0.02688 -0.02325; 0.01075 -0.02341]
  [-0.06392 -0.004831; -0.02664 -0.005704; 0.01066  -0.005858]
  [-0.06333 0.01288; -0.02639 0.01201; 0.01056 0.01186]
'));
test_carto(t_az_eqa(), $lonlat, pdl('
  [-0.054817 -0.027429; 0 -0.027415; 0.054817 -0.027429]
  [-0.054831 0; 0 0; 0.054831 0]
  [-0.054817 0.027429; 0 0.027415; 0.054817 0.027429]
'));
test_carto(t_az_eqd(), $lonlat, pdl('
  [-0.054817 -0.027429; 0 -0.027415; 0.054817 -0.027429]
  [-0.054831 0; 0 0; 0.054831 0]
  [-0.054817 0.027429; 0 0.027415; 0.054817 0.027429]
'), sub {$_[0]->setnantobad->setbadtoval(0)});
test_carto(t_conic(), $conic_slice, pdl('
  [-0.06575 -0.02632; -0.0274 -0.02723; 0.01096 -0.02739]
  [-0.06507 -0.005771; -0.02712 -0.006666; 0.01085 -0.006824]
  [-0.06438 0.01478; -0.02683 0.01389; 0.01073 0.01374]
'));
test_carto(t_gnomonic(), $lonlat, pdl('
  [-0.05489 -0.02746; 0 -0.02742; 0.05489 -0.02746]
  [-0.05489 0; 0 0; 0.05489 0]
  [-0.05489 0.02746; 0 0.02742; 0.05489 0.02746]
'));
test_carto(t_lambert(), $conic_slice, pdl('
  [-0.06875 -0.0329; -0.02865 -0.03388; 0.01146 -0.03406]
  [-0.06786 -0.007293; -0.02828 -0.008263; 0.01131 -0.008434]
  [-0.06699 0.01798; -0.02792 0.01702; 0.01117 0.01686]
'));
test_carto(t_mercator(), $lonlat, pdl('
  [-0.05489 -0.02746; 0 -0.02742; 0.05489 -0.02746]
  [-0.05489 0; 0 0; 0.05489 0]
  [-0.05489 0.02746; 0 0.02742; 0.05489 0.02746]
'));
test_carto(t_orthographic(), $lonlat, pdl('
  [-0.05489 -0.02746; 0 -0.02742; 0.05489 -0.02746]
  [-0.05489 0; 0 0; 0.05489 0]
  [-0.05489 0.02746; 0 0.02742; 0.05489 0.02746]
'));
test_carto(t_sin_lat(), $lonlat, pdl('
  [-0.05489 -0.02746; 0 -0.02742; 0.05489 -0.02746]
  [-0.05489 0; 0 0; 0.05489 0]
  [-0.05489 0.02746; 0 0.02742; 0.05489 0.02746]
'));
my $small_slice = allaxislinvals(double, pdl(-PI()/2,PI/2), pdl(PI/6,PI/4), 3,3);
test_carto(t_sinusoidal(), $small_slice, pdl('
  [-0.02741 0.02742; -0.009135 0.02742; 0.009135 0.02742]
  [-0.02741 0.02056; -0.009137 0.02056; 0.009137 0.02056]
  [-0.02741 0.01371; -0.009138 0.01371; 0.009138 0.01371]
'));
test_carto(t_stereographic(), $conic_slice, pdl('
  [-0.05483 -0.02744; -0.02284 -0.02742; 0.009137 -0.02742]
  [-0.05484 -0.006859; -0.02285 -0.006855; 0.009138 -0.006854]
  [-0.05484 0.01372; -0.02285 0.01371; 0.009138 0.01371]
'));
test_carto(t_vertical(), $small_slice, pdl('
  [-0.02741 0.02742; -0.009135 0.02742; 0.009135 0.02742]
  [-0.02741 0.02056; -0.009137 0.02056; 0.009137 0.02056]
  [-0.02741 0.01371; -0.009138 0.01371; 0.009138 0.01371]
'));
}

{
# Test built-in PDL::Transform::Linear::try_fuse() in t_compose()
my $t1 = t_linear({ scale => [2, 3], pre => [-1, 4], post => [0.5, -1.5] });
my $t2 = t_linear({ rot => 30, pre => [2, -1], post => [3, 5] });
my $fused = t_compose($t2, $t1);
isa_ok $fused, 'PDL::Transform::Linear', 'two t_linear transforms fuse into a single PDL::Transform::Linear';
my $pts = pdl([1, 2], [-3, 4], [0, -5]);
is_pdl $fused->apply($pts), $t2->apply($t1->apply($pts)), 'fused t_linear apply matches sequential composition';
is_pdl $fused->invert($fused->apply($pts)), $pts, 'fused t_linear invert round-trips';

my $s = t_scale([2, 3]);
my $o = t_offset([1, -2]);
my $so = t_compose($s, $o);
isa_ok $so, 'PDL::Transform::Linear', 't_scale o t_offset fuses into a single PDL::Transform::Linear';
is_pdl $so->apply($pts), $s->apply($o->apply($pts)), 'fused t_scale o t_offset matches sequential apply';

my $nf = t_code(sub { $_[0] + 10 });
my $mixed = t_compose($s, $o, $nf);
isa_ok $mixed, 'PDL::Transform::Composition', 'mixed composition with non-fusable transform stays PDL::Transform::Composition';
is scalar(@{$mixed->{params}{clist}}), 2, 'adjacent linear pair collapsed inside 3-element composition';
is $mixed->{name}, 'linear o code', 'composition name reflects post-fusion clist';
is_pdl $mixed->apply($pts), $s->apply($o->apply($nf->apply($pts))), 'mixed fused composition applies in mathematical order';

# Non-square, matmul-compatible fusion (3D -> 2D -> 4D) with non-zero pre and post on both
my $m_in  = pdl([1, 2], [3, -1], [0.5, 4]);                      # (2, 3): 3D -> 2D
my $m_out = pdl([1, 0, -2, 3], [0.5, 2, 1, -1]);                 # (4, 2): 2D -> 4D
my $t_in  = t_linear({ matrix => $m_in,  pre => [1, -2, 0.5], post => [3, -1] });
my $t_out = t_linear({ matrix => $m_out, pre => [-0.5, 2],    post => [1, 2, -3, 4] });
is $t_in->{idim}, 3, 'non-square t_linear idim matches matrix dim(1)';
is $t_in->{odim}, 2, 'non-square t_linear odim matches matrix dim(0)';
ok !defined($t_in->{inv}), 'non-square t_linear has no inverse';
my $rect_fused = t_compose($t_out, $t_in);
isa_ok $rect_fused, 'PDL::Transform::Linear', 'non-square matmul-compatible t_linear pair fuses into PDL::Transform::Linear';
is $rect_fused->{idim}, 3, 'fused non-square t_linear has inner idim';
is $rect_fused->{odim}, 4, 'fused non-square t_linear has outer odim';
my $pts3 = pdl([1, 2, 3], [-2, 0.5, 4]);
is_pdl $rect_fused->apply($pts3), $t_out->apply($t_in->apply($pts3)), 'fused non-square t_linear with pre/post matches sequential apply';
my $pts5 = pdl([1, 2, 3, 9, -7], [-2, 0.5, 4, 11, 13]);
is_pdl $rect_fused->apply($pts5), $t_out->apply($t_in->apply($pts5)), 'non-square t_linear preserves passive higher dims and matches sequential apply';
throws_ok { $t_in->apply($pts3->copy->inplace) } qr/inplace/i, 'non-square t_linear throws when applied inplace';
my $pts_ip = $pts->copy;
$fused->apply($pts_ip->inplace);
is_pdl $pts_ip, $t2->apply($t1->apply($pts)), 'square fused t_linear works inplace';

# Undefined idim/odim throws at composition time; 0-dim transforms (e.g. t_identity) still compose
my $undef_dim = t_linear(scale => [2, 2]);
$undef_dim->{idim} = undef;
throws_ok { t_compose($undef_dim, $t1) } qr/undefined idim\/odim/i, 'composing transform with undefined idim/odim throws';
my $with_id = t_compose($t1, t_identity());
isa_ok $with_id, 'PDL::Transform::Composition', 't_identity (0-dim) still composes with t_linear';
is_pdl $with_id->apply($pts), $t1->apply($pts), 't_linear o t_identity matches t_linear apply';

# Dimensionally incompatible non-square pair throws at composition time
throws_ok { t_compose($t_in, $t_in) } qr/incompatible dimensions/i, 'composing incompatible non-square t_linear pair (3D->2D o 3D->2D) throws';

# Different-dim t_linear pairs fuse via identity-block embedding (2D o 3D, 3D o 2D, and 2D->4D o 3D->3D)
my $t3d = t_linear({ scale => [2, 3, 4], pre => [1, -1, 2], post => [0.5, 1.5, -0.5] });
my $fused_2o3 = t_compose($t2, $t3d);
isa_ok $fused_2o3, 'PDL::Transform::Linear', '2D o 3D square t_linear pair fuses via identity embedding';
is_pdl $fused_2o3->apply($pts3), $t2->apply($t3d->apply($pts3)), 'fused 2D o 3D apply matches sequential apply';
is_pdl $fused_2o3->invert($fused_2o3->apply($pts3)), $pts3, 'fused 2D o 3D invert round-trips';

my $fused_3o2 = t_compose($t3d, $t2);
isa_ok $fused_3o2, 'PDL::Transform::Linear', '3D o 2D square t_linear pair fuses via identity embedding';
is_pdl $fused_3o2->apply($pts3), $t3d->apply($t2->apply($pts3)), 'fused 3D o 2D apply matches sequential apply';
is_pdl $fused_3o2->invert($fused_3o2->apply($pts3)), $pts3, 'fused 3D o 2D invert round-trips';

my $fused_rect_embed = t_compose($t_out, $t3d);
isa_ok $fused_rect_embed, 'PDL::Transform::Linear', '2D->4D o 3D->3D fuses into 3D->5D Linear';
is_pdl $fused_rect_embed->apply($pts3), $t_out->apply($t3d->apply($pts3)), 'fused 2D->4D o 3D->3D matches sequential apply';

# Non-linear square pass-through (3D Linear o 2D Cartography, as used by PDL::Graphics::TriD)
my $trid_like = t_linear(dims => 3, scale => [2, 3, 4]) x t_sinusoidal();
isa_ok $trid_like, 'PDL::Transform::Composition', '3D Linear o 2D Cartography (PDL::Graphics::TriD pattern) composes';
my $pts_cart = pdl([10, 20, 5], [-15, 30, -2]);
is_pdl $trid_like->apply($pts_cart), t_linear(dims => 3, scale => [2, 3, 4])->apply(t_sinusoidal()->apply($pts_cart)), '3D Linear o 2D Cartography applies cleanly on 3D points';

# 3-way linear composition collapses to a single Linear
my $t3 = t_linear(scale => [0.5, 4], post => [1, 1]);
my $fused3 = $t3 x $t2 x $t1;
isa_ok $fused3, 'PDL::Transform::Linear', '3-way linear composition collapses to single Linear';
my $exp3 = $t3->apply($t2->apply($t1->apply($pts)));
is_pdl $fused3->apply($pts), $exp3, '3-way fused apply matches sequential apply';
is_pdl $fused3->invert($exp3), $pts, '3-way fused invert recovers input';

# Incompatible metadata prevents fusion; compatible metadata fuses
my $u1 = t_linear(scale => [2, 2], ounit => ['m', 'm']);
my $u2 = t_linear(scale => [3, 3], iunit => ['deg', 'deg']);
isa_ok $u2 x $u1, 'PDL::Transform::Composition', 'incompatible iunit/ounit prevents fusion';

my $ty1 = t_linear(scale => [2, 2], otype => ['X', 'Y']);
my $ty2 = t_linear(scale => [3, 3], itype => ['RA', 'DEC']);
isa_ok $ty2 x $ty1, 'PDL::Transform::Composition', 'incompatible itype/otype prevents fusion';

my $c1 = t_linear(scale => [2, 2], ounit => ['m', 'm'], otype => ['X', 'Y']);
my $c2 = t_linear(scale => [3, 3], iunit => ['m', 'm'], itype => ['X', 'Y']);
isa_ok $c2 x $c1, 'PDL::Transform::Linear', 'compatible metadata fuses';

# Singular / non-invertible factor forces inv => undef
my $sing = t_linear(matrix => pdl([1, 0], [0, 0]));
my $reg  = t_linear(scale => [2, 3]);
my $fused_sing = $reg x $sing;
isa_ok $fused_sing, 'PDL::Transform::Linear', 'singular linear still fuses';
ok !defined($fused_sing->{inv}), 'fused singular linear has inv => undef';
throws_ok { $fused_sing->invert(pdl(1, 2)) } qr/no inverse/i, 'inverting singular fused linear croaks';
}

done_testing;
