# Represent any C type.
# Type contains the size of arrays, which is either constant
# or resolved (into an object) from resolveobj.

package # hide from PAUSE/MetaCPAN
  PDL::PP::CType;
use strict;
use warnings;
use Carp;

# new PDL::PP::CType(resolveobj,str)

sub new {
	my $this = bless {},shift;
	$this->parsefrom(shift) if @_;
	return $this;
}

sub stripptrs {
	my($this,$str) = @_;
	$this->{WasDollar} = 1 if $str =~ s/^\$//;
	if($str =~ s/^\s*(\w+)\s*$/$1/g) {
		$this->{ProtoName} = $str;
		return [];
	}
	# Now, recall the different C syntaxes. First priority is a pointer:
	return [["PTR"], @{$this->stripptrs($1)}] if $str =~ /^\s*\*(.*)$/;
	return $this->stripptrs($1) if $str =~ /^\s*\(.*\)\s*$/; # XXX Should try to see if a funccall.
	return [["ARR",$2], @{$this->stripptrs($1)}] if $str =~ /^(.*)\[([^]]*)\]\s*$/;
	Carp::confess("Invalid C type '$str'");
}

# XXX Correct to *real* parsing. This is only a subset.
sub parsefrom {
	my($this,$str) = @_;
# First, take the words in the beginning
	$str =~ /^\s*((?:\w+\b\s*)+)([^[].*)$/;
	@$this{qw(Base Chain)} = ($1, $this->stripptrs($2));
}

sub get_decl {
	my($this,$name,$opts) = @_;
	for(@{$this->{Chain}}) {
		my ($type, $arg) = @$_;
		if($type eq "PTR") {$name = "*$name"}
		elsif($type eq "ARR") {
			if($opts->{VarArrays2Ptrs}) {
				$name = "*$name";
			} else {
				$name = "($name)[$arg]";
			}
		} else { confess("Invalid decl @$_") }
	}
	$name = "*$name" if $opts->{AddIndirect};
	return "$this->{Base} $name";
}

# Useful when parsing argument decls
sub protoname { return shift->{ProtoName} }

sub get_copy {
  my($this,$from,$to) = @_;
  return PDL::PP::pp_line_numbers(__LINE__, <<EOF) if !@{$this->{Chain}};
($to) = ($from); /* CType.get_copy */
EOF
  # strdup loses portability :(
  return PDL::PP::pp_line_numbers(__LINE__, <<EOF) if $this->{Base} =~ /^\s*char\s*$/ and @{$this->{Chain}} == 1;
($to) = malloc(strlen($from)+1); strcpy($to,$from); /* CType.get_copy */
EOF
  return PDL::PP::pp_line_numbers(__LINE__, <<EOF) if $this->{Base} =~ /^\s*SV\s*$/;
($to) = newSVsv($from); /* CType.get_copy */
EOF
  my $code = $this->get_malloc($to,$from);
  return PDL::PP::pp_line_numbers(__LINE__, <<EOF) if !defined $code; # pointer
($to) = ($from); /* CType.get_copy */
EOF
  my ($deref0,$deref1,$prev,$close) = ($from,$to);
  my $no = 0;
  for(@{$this->{Chain}}) {
          my ($type, $arg) = @$_;
          if($type eq "PTR") {confess("Cannot copy pointer, must be array");}
          elsif($type eq "ARR") {
                  $no++;
                  $arg = "$this->{ProtoName}_count" if $this->is_array;
                  $prev .= PDL::PP::pp_line_numbers(__LINE__, <<EOF);
if (!$deref0) {$deref1=0;} /* CType.get_copy */
else {int __malloc_ind_$no;
  for(__malloc_ind_$no = 0;
      __malloc_ind_$no < $arg;
      __malloc_ind_$no ++) {
EOF
                  $deref0 .= "[__malloc_ind_$no]";
                  $deref1 .= "[__malloc_ind_$no]";
                  $close .= PDL::PP::pp_line_numbers(__LINE__, <<EOF);
}}
EOF
          } else { confess("Invalid decl @$_") }
  }
  $code . $prev . PDL::PP::pp_line_numbers(__LINE__, <<EOF) . $close;
$deref1 = $deref0;
EOF
}

sub get_free {
  my($this,$from) = @_;
  my $single_ptr = @{$this->{Chain}} == 1 && $this->{Chain}[0][0] eq 'PTR';
  return PDL::PP::pp_line_numbers(__LINE__, <<EOF) if $this->{Base} =~ /^\s*SV\s*$/ and $single_ptr;
SvREFCNT_dec($from); /* CType.get_free */
EOF
  return PDL::PP::pp_line_numbers(__LINE__, <<EOF) if $this->{Base} =~ /^\s*char\s*$/ and $single_ptr;
free($from); /* CType.get_free */
EOF
  return "" if !@{$this->{Chain}} or $this->{Chain}[0][0] eq 'PTR';
  croak("Can only free one layer!\n") if @{$this->{Chain}} > 1;
  PDL::PP::pp_line_numbers(__LINE__, <<EOF)
free($from); /* CType.get_free */
EOF
}

sub need_malloc {
  my($this) = @_;
  grep /(ARR|PTR)/, map $_->[0], @{$this->{Chain}};
}

# returns with the array string - undef if a pointer not needing malloc
sub get_malloc {
  my($this,$assignto) = @_;
  my $str = "";
  for(@{$this->{Chain}}) {
    my ($type, $arg) = @$_;
    return if $type eq "PTR";
    confess "Invalid decl (@$_)" if $type ne "ARR";
    $arg = "$this->{ProtoName}_count" if $this->is_array;
    $str .= PDL::PP::pp_line_numbers(__LINE__, <<EOF)
$assignto = malloc(sizeof(*$assignto) * $arg); /* CType.get_malloc */
EOF
  }
  $str;
}

sub is_array {
  my ($self) = @_;
  @{$self->{Chain}} &&
    @{$self->{Chain}[-1]} &&
    $self->{Chain}[-1][0] eq 'ARR' &&
    !$self->{Chain}[-1][1];
}

1;
