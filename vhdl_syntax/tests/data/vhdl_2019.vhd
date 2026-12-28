-- Exercises the syntax added in VHDL-2019. Only syntactically meaningful.
package stream_pkg is
  type stream_t is record
    data  : bit_vector;
    valid : bit;
    ready : bit;
  end record;
  type stream_array_t is array (natural range <>) of stream_t;
  type empty_t is record
  end record;

  view master_v of stream_t is
    data, valid : out;
    ready       : in;
  end view master_v;
  alias slave_v is master_v'converse;

  type counter_t is protected
    generic (init : integer := 0; step : integer := 1;);
    procedure increment;
    impure function get return integer;
    alias count is get [return integer];
    private variable value : integer := init;
  end protected counter_t;
  type fast_counter_t is new counter_t generic map (step => 10);
  type counter_ptr_t is access counter_t generic map (step => 2);

  subtype range_rec_t is integer'range'record;
  constant full_range_c : range_rec_t := integer'range'value;
  constant wide_c : boolean := true when full_range_c.right > 2 ** 31 else false;
  attribute note : integer;
  attribute note of master_v : view is 1 when wide_c else 2;

  function resize (a : bit_vector) return r of bit_vector;

  component stage
    port (
      s : view slave_v;
      m : view master_v;
    );
  end;
end package;

entity stage is
  generic (
    type data_t;
    type elem_t is private;
    type index_t is (<>);
    type list_t is array (index_t range <>) of elem_t;
  );
  port (
    clk    : in bit;
    inputs : view (slave_v) of stream_array_t(0 to 3);
    output : view master_v of stream_t;
    any    : in type is private;
  );
end entity;

architecture rtl of stage is
  shared variable counter : counter_t generic map (init => 3);
  signal level : integer := 1 when wide_c else 0;
begin
  log parameter map (message => "concurrent");

  u : stage
    generic map (data_t => bit, "="[bit, bit return boolean] => "=")
    port map (clk => clk when wide_c else '0');

  main : process (clk) is
    procedure run (a : integer) is
    begin
      return when a = 0;
      log("running");
    end procedure;

    function pick (a : integer) return integer is
    begin
      return 1 when a > 1 else 2 when a > 0;
      return (3 when a = 0 else 4);
    end function;

    variable v : integer;
  begin
    scoped : block is
      variable e : empty_t := empty_t'();
    begin
      v := unaffected when clk = '0' else pick(1);
      swap generic map (t => integer) parameter map (v, v);
    end block scoped;
    v := max generic map (t => integer) (v, 1);
  end process;
end architecture;
