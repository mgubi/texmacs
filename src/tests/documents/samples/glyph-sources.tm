<TeXmacs|2.1>

<style|generic>

<\body>
  The text of a PDF says the characters the typesetter drew a glyph for
  (#950), also when one glyph is drawn for several of them.

  Letters of a style and symbols, which a TeX font draws with the same
  glyph: bold <with|font-series|bold|<math|a f>>, then the math symbol
  <math|\<b-f\>>; <with|font-series|bold|<math|\<b-alpha\> \<alpha\>>> and
  <math|\<b-alpha\>>.

  The sizes of a TeX font, which share one program:
  <with|font-series|bold|<with|font-size|1.19|<math|f a>>
  <math|\<b-x\> f a>>.

  A symbol and the letters of a style drawn with the same font:
  <math|\<bbb-R\>> and <with|math-font|Bbb|<math|R x>>.

  Signs of a symbol font, which are letters there: <math|\|x\| \{y\}
  <around|\||z|\|>>, <error|oops>, and big operators: <math|<big|cup>
  <big|oplus> <big|sum>>; one glyph for a symbol, then for a sign:
  <math|a\<setminus\>b>, <math|a\\b>.

  Ligatures: office, fluffy, affine, Donaudampfschifffahrt; signs: --
  and ---.

  A negation drawn with two glyphs: <math|x\<neq\>y>, and a delimiter
  drawn with pieces: <math|<around*|(|<tabular*|<tformat|<table|<row|<cell|1>>|<row|<cell|2>>|<row|<cell|3>>>>>|)>>.
</body>

<initial|<\collection>
</collection>>
