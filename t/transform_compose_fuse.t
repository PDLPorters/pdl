use strict;
use warnings;
use PDL::LiteF;
use PDL::Transform;
use Test::More;
use Test::PDL;
use Test::Exception;

subtest 'stack-based try_fuse and Linear::try_fuse hardening' => sub {
  my $t1 = t_linear(scale => [2, 3], pre => [1, -1], post => [0.5, 2]);
  my $t2 = t_linear(rot => 30, pre => [-2, 1], post => [3, -4]);
  my $t3 = t_linear(scale => [0.5, 4], post => [1, 1]);

  my $fused = $t3 x $t2 x $t1;
  isa_ok($fused, 'PDL::Transform::Linear', '3-way linear composition collapses to single Linear');

  my $pts = pdl([1, 2], [-3, 4], [0.5, -1.5]);
  my $expected = $t3->apply($t2->apply($t1->apply($pts)));
  is_pdl($fused->apply($pts), $expected, '3-way fused apply matches sequential apply');
  is_pdl($fused->invert($expected), $pts, '3-way fused invert recovers input');

  # Dimension-polymorphic idim == 0 / odim == 0
  my $poly = t_linear(scale => [2, 2]);
  $poly->{idim} = 0;
  $poly->{odim} = 0;
  $poly->{params}{idim} = 0;
  $poly->{params}{odim} = 0;
  my $t_fixed = t_linear(scale => [3, 4]);
  my $poly_fused = $t_fixed x $poly;
  isa_ok($poly_fused, 'PDL::Transform::Linear', 'dimension-polymorphic Linear fuses');
  is($poly_fused->{idim}, 2, 'polymorphic fused idim resolved');
  is($poly_fused->{odim}, 2, 'polymorphic fused odim resolved');

  # Incompatible metadata prevents fusion
  my $u1 = t_linear(scale => [2, 2], ounit => ['m', 'm']);
  my $u2 = t_linear(scale => [3, 3], iunit => ['deg', 'deg']);
  my $unfused_unit = $u2 x $u1;
  isa_ok($unfused_unit, 'PDL::Transform::Composition', 'incompatible iunit/ounit prevents fusion');

  my $ty1 = t_linear(scale => [2, 2], otype => ['X', 'Y']);
  my $ty2 = t_linear(scale => [3, 3], itype => ['RA', 'DEC']);
  my $unfused_type = $ty2 x $ty1;
  isa_ok($unfused_type, 'PDL::Transform::Composition', 'incompatible itype/otype prevents fusion');

  # Compatible metadata fuses
  my $c1 = t_linear(scale => [2, 2], ounit => ['m', 'm'], otype => ['X', 'Y']);
  my $c2 = t_linear(scale => [3, 3], iunit => ['m', 'm'], itype => ['X', 'Y']);
  my $fused_meta = $c2 x $c1;
  isa_ok($fused_meta, 'PDL::Transform::Linear', 'compatible metadata fuses');

  # Singular / non-invertible factor forces inv => undef
  my $sing = t_linear(matrix => pdl([1, 0], [0, 0]));
  my $reg  = t_linear(scale => [2, 3]);
  my $fused_sing = $reg x $sing;
  isa_ok($fused_sing, 'PDL::Transform::Linear', 'singular linear still fuses');
  ok(!defined($fused_sing->{inv}), 'fused singular linear has inv => undef');
  throws_ok { $fused_sing->invert(pdl(1, 2)) } qr/no inverse/i, 'inverting singular fused linear croaks';
};

subtest 't_cast' => sub {
  my $tc_str = t_cast('float');
  isa_ok($tc_str, 'PDL::Transform::Cast', 't_cast returns Cast transform');
  ok(!defined($tc_str->{inv}), 't_cast has inv => undef');

  my $in = pdl(double, [1.5, 2.25, 3.75]);
  my $out = $in->apply($tc_str);
  is($out->type->ioname, 'float', 't_cast converts double to float');
  is_pdl($out, float([1.5, 2.25, 3.75]), 't_cast values preserved');

  my $tc_obj = t_cast(PDL::byte());
  my $out_b = pdl(double, [1, 2, 3])->apply($tc_obj);
  is($out_b->type->ioname, 'byte', 't_cast accepts PDL::Type object');

  # Preserves BAD values
  my $bad_in = pdl(double, [1.0, 2.0, 3.0])->setbadat(1);
  my $bad_out = $bad_in->apply($tc_str);
  ok($bad_out->badflag, 't_cast preserves badflag');
  ok($bad_out->isbad->at(1), 't_cast preserves BAD element');
  is($bad_out->type->ioname, 'float', 't_cast with BAD converts type');

  # Validation and non-invertibility
  throws_ok { t_cast('not_a_real_type') } qr/unknown PDL type/i, 't_cast croaks on unknown type string';
  throws_ok { $tc_str->invert($out) } qr/no inverse/i, 't_cast croaks on invert';
  throws_ok { !$tc_str } qr/no inverse/i, 't_cast croaks on inverse';
};

subtest 't_on_dims' => sub {
  my $rot = t_rot(90);
  my $td0 = t_on_dims([0], $rot);
  is($td0->{idim}, 0, 't_on_dims idim is 0');
  is($td0->{odim}, 0, 't_on_dims odim is 0');

  # Validation at construction time
  throws_ok { t_on_dims([], $rot) } qr/non-empty/i, 't_on_dims rejects empty dims';
  throws_ok { t_on_dims('0', $rot) } qr/non-empty/i, 't_on_dims rejects non-arrayref';
  throws_ok { t_on_dims([-1], $rot) } qr/non-negative/i, 't_on_dims rejects negative axis';
  throws_ok { t_on_dims([1, 1], $rot) } qr/duplicate/i, 't_on_dims rejects duplicate axis';

  # Validation at apply time
  throws_ok { pdl([1, 2])->apply(t_on_dims([2], $rot)) } qr/out of range/i,
    't_on_dims croaks when axis out of range';

  my $rank_changer = t_code(sub { $_[0]->sumover });
  throws_ok { sequence(2, 3)->apply(t_on_dims([0], $rank_changer)) } qr/changed ndarray rank/i,
    't_on_dims croaks when inner transform changes rank';

  # Identity leading dims [0]
  my $v2 = pdl([1, 0], [0, 1]);
  is_pdl($v2->apply($td0), $v2->apply($rot), 't_on_dims([0], ...) matches direct apply');

  # 3D non-involution permutation: dims [2, 0] -> fwd = (2, 0, 1), inv = (1, 2, 0)
  my $data3d = sequence(double, 3, 4, 2); # shape (3, 4, 2); axis 2 has length 2
  my $scale2 = t_linear(scale => [2, 5], post => [1, -3]);
  my $td_noninv = t_on_dims([2, 0], $scale2);

  my $res3d = $data3d->apply($td_noninv);
  is_deeply([$res3d->dims], [3, 4, 2], '3D non-involution t_on_dims([2, 0], ...) restores original shape');

  # Reference: manually move (2, 0, 1), apply $scale2, then restore with inverse perm (1, 2, 0)
  my $ref3d = $data3d->reorder(2, 0, 1)->apply($scale2)->reorder(1, 2, 0);
  is_pdl($res3d, $ref3d, '3D non-involution t_on_dims([2, 0], ...) values match exact inverse permutation');

  # Inversion via !$td_noninv
  my $inv_td = !$td_noninv;
  is_pdl($res3d->apply($inv_td), $data3d, '3D non-involution !$t recovers original 3D ndarray');

  # Non-invertible inner transform
  my $td_cast = t_on_dims([1], t_cast('float'));
  ok(!defined($td_cast->{inv}), 't_on_dims with non-invertible inner has inv => undef');
};

subtest 't_map and Map x Map fusion' => sub {
  my $img = sequence(double, 8, 8);
  my $shift1 = t_offset([1, 0]);
  my $shift2 = t_offset([0, 1]);

  my $tm1 = t_map($shift1, { pix => 1, m => 'linear', b => 't' });
  isa_ok($tm1, 'PDL::Transform::Map', 't_map returns Map transform');
  is($tm1->{idim}, 2, 't_map default idim is 2');
  is($tm1->{odim}, 2, 't_map default odim is 2');
  ok(!defined($tm1->{inv}), 't_map has inv => undef');

  my $mapped_via_apply = $img->apply($tm1);
  my $mapped_direct    = $shift1->map($img, { pix => 1, method => 'linear', bound => 't' });
  is_pdl($mapped_via_apply, $mapped_direct, 't_map apply matches direct ->map()');

  # Recursive ->map() guard
  throws_ok { $tm1->map($img) } qr/cannot use t_map inside map/i,
    '->map() croaks on direct t_map';
  throws_ok { ($tm1 x t_cast('double'))->map($img) } qr/cannot use t_map inside map/i,
    '->map() croaks on t_map inside t_compose';
  throws_ok { t_on_dims([0, 1], $tm1)->map($img) } qr/cannot use t_map inside map/i,
    '->map() croaks on t_map inside t_on_dims';

  # Map x Map fusion with normalized option aliases (pix/pixel/nf, m/method, b/boundary)
  my $tm2 = t_map($shift2, { pixel => 1, Method => 'linear', Boundary => 't' });
  my $fused_map = $tm2 x $tm1;
  isa_ok($fused_map, 'PDL::Transform::Map', 'compatible pix=>1 t_map x t_map fuses');
  my $direct_fused = ($shift2 x $shift1)->map($img, { pix => 1, method => 'linear', bound => 't' });
  is_pdl($img->apply($fused_map), $direct_fused, 'fused t_map matches single-pass composed map');

  # Map x Map does NOT fuse when pix => 0
  my $tm_nopix1 = t_map($shift1, { pix => 0, method => 'linear' });
  my $tm_nopix2 = t_map($shift2, { pix => 0, method => 'linear' });
  isa_ok($tm_nopix2 x $tm_nopix1, 'PDL::Transform::Composition', 't_map does not fuse when pix => 0');

  # Map x Map does NOT fuse when $t1 has template/match
  my $tm_tpl1 = t_map($shift1, { pix => 1, method => 'linear', match => [8, 8] });
  isa_ok($tm2 x $tm_tpl1, 'PDL::Transform::Composition', 't_map does not fuse when inner has template/match');

  # Map x Map does NOT fuse when options differ
  my $tm_diff = t_map($shift2, { pix => 1, method => 'sample', boundary => 't' });
  isa_ok($tm_diff x $tm1, 'PDL::Transform::Composition', 't_map does not fuse when normalized options differ');
};

done_testing();
