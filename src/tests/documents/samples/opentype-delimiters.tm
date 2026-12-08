<TeXmacs|2.1.5>

<style|article>

<\body>
  <doc-data|<doc-title|Assembled delimiters in the text layer>>

  A delimiter which a mathematical font builds from pieces is one
  character in the text of the PDF, whatever its pieces are, also when
  other delimiters share them (#943). The larger sizes of a delimiter, a
  radical or a big operator stand for their character, also those of the
  hand-tuned TeX Gyre fonts.

  <section|Latin Modern Math>

  <\with|math-font|Latin Modern Math>
    <\equation*>
      <around*|(|<tabular*|<tformat|<table|<row|<cell|1>>|<row|<cell|2>>|<row|<cell|3>>|<row|<cell|4>>|<row|<cell|5>>|<row|<cell|6>>>>>|)>,<space|1em><around*|[|<tabular*|<tformat|<table|<row|<cell|1>>|<row|<cell|2>>|<row|<cell|3>>|<row|<cell|4>>|<row|<cell|5>>|<row|<cell|6>>>>>|]>,<space|1em><around*|{|<tabular*|<tformat|<table|<row|<cell|1>>|<row|<cell|2>>|<row|<cell|3>>|<row|<cell|4>>|<row|<cell|5>>|<row|<cell|6>>>>>|}>,<space|1em><around*|\<langle\>|<frac|<frac|1|2>|<frac|3|4>>|\<rangle\>>,<space|1em><sqrt|<frac|<frac|1|2>|<frac|3|4>>>
    </equation*>

    <\equation*>
      <around*|\<lceil\>|<tabular*|<tformat|<table|<row|<cell|1>>|<row|<cell|2>>|<row|<cell|3>>|<row|<cell|4>>|<row|<cell|5>>|<row|<cell|6>>>>>|\<rceil\>>,<space|1em><around*|\<lfloor\>|<tabular*|<tformat|<table|<row|<cell|1>>|<row|<cell|2>>|<row|<cell|3>>|<row|<cell|4>>|<row|<cell|5>>|<row|<cell|6>>>>>|\<rfloor\>>,<space|1em><around*|[|<tabular*|<tformat|<table|<row|<cell|1>>|<row|<cell|2>>|<row|<cell|3>>|<row|<cell|4>>|<row|<cell|5>>|<row|<cell|6>>>>>|]>
    </equation*>
  </with>

  <section|TeX Gyre Termes>

  <\with|font|termes|math-font|math-termes>
    <\equation*>
      <around*|\<langle\>|<frac|<frac|1|2>|<frac|3|4>>|\<rangle\>>,<space|1em><sqrt|<frac|<frac|1|2>|<frac|3|4>>>,<space|1em><sqrt|<tabular*|<tformat|<table|<row|<cell|1>>|<row|<cell|2>>|<row|<cell|3>>|<row|<cell|4>>|<row|<cell|5>>|<row|<cell|6>>>>>>,<space|1em><around*|(|<tabular*|<tformat|<table|<row|<cell|1>>|<row|<cell|2>>|<row|<cell|3>>|<row|<cell|4>>|<row|<cell|5>>|<row|<cell|6>>>>>|)>,<space|1em><around*|{|<tabular*|<tformat|<table|<row|<cell|1>>|<row|<cell|2>>|<row|<cell|3>>|<row|<cell|4>>|<row|<cell|5>>|<row|<cell|6>>>>>|}>
    </equation*>
  </with>
</body>

<initial|<\collection>
</collection>>
