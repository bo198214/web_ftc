#!/usr/bin/python3
"""Tree Fraction Calculator: CGI script that computes with LCDivTree.hs.

Runs with Python 3.6 or later and needs only the standard library.
"""

import html
import os
import re
import subprocess
import sys
import tempfile
import time
from string import Template
from urllib.parse import unquote_plus

# where hugs is installed, there must also be a directory tmp
PREFIX = '/var/www/vhosts/h17167.web83.alfahosting-server.de/files/usr'
LATEXSHOW = 'showAsLatex'
# LATEXSHOW = 'showAsLatextf'

# where browsers load KaTeX from; can also be a local copy, e.g. '/katex'
KATEX = 'https://cdn.jsdelivr.net/npm/katex@0.19.2/dist'

# bigger requests (in bytes) are ignored, i.e. show the start page
MAX_POST = 1000000
# biggest number of cells
MAX_CELLS = 99
# biggest allowed number in the input, a number n is expanded to n nested Frac
MAX_NUMBER = 1000
# room for the haskell expressions of all cells together (in characters),
# hugs runs out of memory below that anyway
MAX_ROOM = 500000
# number of tokens that are read for all cells together
MAX_STEPS = 1000000

# haskell functions that sort the elements inside [...], by the value of the
# order button
ORDERS = {'one': 'arrangeAtOne'}


# ---------------------------------------------------------------- request

def read_params():
    """The parameters of the request, the first value of each name."""
    if os.environ.get('REQUEST_METHOD') == 'POST':
        length = int(os.environ.get('CONTENT_LENGTH') or 0)
        if length > MAX_POST:
            return {}
        query = sys.stdin.buffer.read(length).decode('latin-1')
    else:
        query = os.environ.get('QUERY_STRING', '')
    params = {}
    for pair in query.split('&'):
        name, _, value = pair.partition('=')
        params.setdefault(unquote_plus(name, 'latin-1'),
                          unquote_plus(value, 'latin-1'))
    return params


def edit_cells(params):
    """Apply the pressed button.

    Returns the input of each cell and the haskell functions to sort cells
    with (by the index of the cell).
    """
    def get(name):
        return params.get(name, '')

    n = get('n')
    n = int(n) if re.match(r'[0-9]{1,9}\Z', n) else 3
    n = max(3, min(n, MAX_CELLS))
    cells = [get('input%d' % i) for i in range(n)]
    arrange = {}

    for i in range(n):
        if get('clear%d' % i):
            cells[i] = ''
        if get('op%d' % i):
            cells[i] = '%s(%s)' % (get('op%d' % i), cells[i])
        if get('inc%d' % i):
            cells[i] = '(%s)+1' % cells[i]
        if get('leftInc%d' % i):
            cells[i] = '1+(%s)' % cells[i]
        if get('order%d' % i) in ORDERS:
            arrange[i] = ORDERS[get('order%d' % i)]
        if get('fromOne%d' % i):
            cells[i] = cells[0]
        if get('fromTwo%d' % i):
            cells[i] = cells[1]
        if get('fromThree%d' % i):
            cells[i] = cells[2]
        if get('toOne%d' % i):
            cells[0] = cells[i]
        if get('toTwo%d' % i):
            cells[1] = cells[i]

    for i in range(3, n):
        if get('delete%d' % i):
            del cells[i]
            break
    if get('op'):
        cells[2] = '(%s)%s(%s)' % (cells[0], get('op'), cells[1])
    if get('swap'):
        cells[0], cells[1] = cells[1], cells[0]
    if get('newcell') and len(cells) < MAX_CELLS:
        cells.append('')
    return cells, arrange


# ----------------------------------------------------------------- haskell

OPERATORS = {
    ',': ',',
    '(': '(',
    ')': ')',
    '*': ' `umul` ',
    'o': ' %* ',
    # this should be c, but for variety keep it
    # cancel is the ncancel implementation while c is the oc implementation
    '%': ' cancel ',
    '~': ' inv ',
    '+': ' %+ ',
}


class Converter:
    """Converts inputs to haskell, with limits for all cells together."""

    def __init__(self):
        self.room = MAX_ROOM
        self.steps = MAX_STEPS

    def to_haskell(self, text):
        """Convert [a1,a2,...;b1,b2,...] into a haskell expression.

        Reads up to the first error. The result is empty if the input is
        empty or too big.
        """
        out = []
        size = 0
        # for each open [ the index in out, where the denominator would end
        # if there is no ;
        open_brackets = []
        for match in re.finditer(r'\s*([0-9]+|\S)', text, re.ASCII):
            token = match.group(1)
            if token == '[':
                part = '(Frac ['
                open_brackets.append(len(out) + 1)
                out += [part, '']
            elif token == ';':
                part = '] ['
                out.append(part)
                if open_brackets:
                    open_brackets[-1] = None
            elif token == ']':
                if not open_brackets:
                    break  # error, no matching [
                part = '])'
                out.append(part)
                start = open_brackets.pop()
                if start is not None:
                    out[start] = '] ['
            elif re.match('[0-9]', token):
                digits = token.lstrip('0') or '0'
                if len(digits) > 9 or int(digits) > MAX_NUMBER:
                    break  # error
                number = int(digits)
                if number < 5:
                    part = 'rf%d' % number
                else:
                    part = '(Frac [] [' * number + '])' * number
                out.append(part)
            elif token in OPERATORS:
                part = OPERATORS[token]
                out.append(part)
            else:
                break  # error
            size += len(part)
            self.steps -= 1
            if size > self.room or self.steps < 0:
                return ''  # error, too big
        self.room -= size
        return ''.join(out)


def run_hugs(cells, arrange):
    """Evaluate the cells, returns a list of (LaTeX, text notation)."""
    converter = Converter()
    program = ['module Main where\nimport LCDivTree\nmain = putStr ( "" ']
    for i, cell in enumerate(cells):
        expression = converter.to_haskell(cell)
        if expression:
            if i in arrange:
                expression = '%s (%s)' % (arrange[i], expression)
            program.append(
                '++ (%s(%s)) ++ "#" ++ (showAsSimple (%s)) ++ "\\n"'
                % (LATEXSHOW, expression, expression))
        else:
            program.append('++ "#" ++ "\\n"')
    program.append(')\n')

    env = dict(os.environ)
    env['PATH'] = PREFIX + '/bin:' + env.get('PATH', os.defpath)
    env['LD_LIBRARY_PATH'] = '::' + PREFIX + '/lib'
    handle, name = tempfile.mkstemp('.hls', 'ftc_hugs.', PREFIX + '/tmp')
    try:
        with os.fdopen(handle, 'w', encoding='ascii') as program_file:
            program_file.write(''.join(program))
        output = subprocess.run(['runhugs', name], env=env,
                                stdout=subprocess.PIPE).stdout
    finally:
        os.unlink(name)

    lines = output.decode('latin-1').split('\n')
    results = []
    for i in range(len(cells)):
        parts = (lines[i] if i < len(lines) else '').split('#')
        results.append((parts[0] or '\\bot',
                        parts[1] if len(parts) > 1 else ''))
    return results


# -------------------------------------------------------------------- page

CELL = Template('''\
<table>
  <tr><td><table><tr>
     <td>${number}.</td>
     <td><input type="submit" title="cancel fractional tree" name="op${i}" value="%"></input></td>
     <td><input type="submit" title="invert" name="op${i}" value="~"></input></td>
     <td><input type="submit" title="increment" name="inc${i}" value="+1"></input></td>
     <td><input type="submit" title="left increment" name="leftInc${i}" value="1+"></input></td>
     <td><button type="submit" title="sort the elements by the order at 1" name="order${i}" value="one">&lt;<sub>1</sub></button></td>
     <td><input type="submit" title="clear" name="clear${i}" value="c"></input></td>
     ${delete}
  </tr></table></td></tr>
  <tr><td><span class="math">${tex}</span></td></tr>
  <tr><td><table><tr>
     <td><input type="text" name="input${i}" value="${simple}" size="20" maxlength="100000"></input></td>
     <td><input type="submit" name="enter${i}" value="enter"></input></td>
  </tr></table></td></tr>
  <tr><td><table><tr>
     ${transfer} 
  </tr></table></td></tr>
</table>
''')

HEAD = Template(r'''<!DOCTYPE html PUBLIC "-//W3C//DTD XHTML 1.0 Strict//EN" "http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd">
<html>
<head>
  <meta http-equiv="Content-Type" content="text/html; charset=US-ASCII"/>
  <title>Tree Fraction Calculator</title>
  <link rel="stylesheet" type="text/css" href="${katex}/katex.min.css"/>
  <script type="text/javascript" defer="defer" src="${katex}/katex.min.js"></script>
  <script type="text/javascript">
    document.addEventListener("DOMContentLoaded", function () {
      document.querySelectorAll(".math").forEach(function (el) {
        katex.render(el.textContent, el, {throwOnError: false});
      });
    });
  </script>
  <style type="text/css">
    span {background-color: #e8e8e8}
    .math, .math span {background-color: transparent}
    .math {white-space: nowrap}
    /* tall KaTeX braces have invisible boxes that would cover the buttons */
    input, button {position: relative; z-index: 1}
    button sub {line-height: 0}
  </style>
</head>
<body>
<div style="text-align: center;"><h1>Tree Fraction Calculator</h1>
<!-- action="http://ppewww.physics.gla.ac.uk/~flavell/cgi/showquery" -->
<form action="ftc.py" method="post">
<table><tr>

<td>${cell1}</td>

<td><table>
  <tr><td align="center"><input type="submit" title="addition" name="op" value="+"/></td></tr>
  <tr><td align="center"><input type="submit" title="uncancelled multiplication" name="op" value="*"></input></td></tr>
  <tr><td align="center"><input type="submit" title="canceled multiplication" name="op" value="o"></input></td></tr>
  <tr><td align="center"><input type="submit" title="swap cell 1 and 2" name="swap" value="swap"></input></td></tr>
</table></td>

<td>${cell2}</td>
<td>
  <table><tr><td>${op}</td></tr><tr><td>=</td></tr></table>
</td>
<td>${cell3}</td>

</tr></table>''')

FOOT = Template('''<div><input type="hidden" name="n" value="${n}"/>
<input type="submit" title="create extra cell" name="newcell" value="new cell"></input>
<input type="hidden" name="showExplanation" value="${showExplanation}"/>
<input type="submit" title="toggle explanation" name="toggleExplanation" value="toggle explanation"/>
</div></form>
</div>''')

EXPLANATION = Template(r'''
<div>
To have a fast visual effect ;) try the following: 
<ol>
<li>Enter <span>4</span> in the 1st cell, enter <span>~5</span> in the 2nd cell, press then <span>*</span> (uncancelled multiplication) between them. A big expression on the right side (3rd cell) appears,</li>
<li>now press <span>%</span> (cancel) on the 3rd cell</li>
<li>and enjoy reducing the right side.</li>
</ol>
Some more examples you should try: 
<table border="1">
<tr><td>general equation</td><td>examples (the subscripts mean the assigned cell)</td></tr>
<tr><td>xo(~x)=1</td><td>enter <span>[1,2,3]</span><sub>1</sub>, <span>~[1,2,3]</span><sub>2</sub>, press <span>*</span>, <span>%</span><sub>3</sub></td></tr>
<tr><td>(1+x)o(~x)=x+1</td>
    <td>enter <span>[1,2,3,4]</span><sub>1</sub>, press <span>to2</span><sub>1</sub>, <span>~</span><sub>1</sub>, <span>1+</span><sub>1</sub>, <span>o</span></td>
</tr>
<tr><td>~(xoy)=(~y)o(~x)</td>
    <td>enter <span>4</span><sub>1</sub>, <span>~5</span><sub>2</sub>, press <span>o</span>, <span>new cell</span>, <span>as3</span><sub>4</sub>,
        <span>swap</span>, <span>~</span><sub>1</sub>, <span>~</span><sub>2</sub>, <span>o</span>, <span>~</span><sub>3</sub><br/>
        cell 3 and 4 should be equal, press <span>x</span><sub>4</sub></td>
</tr>
<tr><td>(xo(~y))o(yoz)=xoz</td>
    <td>enter <span>4 * (~3)</span><sub>1</sub>, press <span>enter</span><sub>1</sub>, <span>%</span><sub>1</sub>, enter <span>3 o (~5)</span><sub>2</sub>, press <span>enter</span><sub>2</sub>, <span>o</span>, enter <span>4 o (~5)</span><sub>3</sub>, press <span>enter</span></td>
</tr>
<tr><td>?</td>
    <td>enter <span>[1,2,3]</span><sub>1</sub>, <span>[2,3,4]</span><sub>2</sub>, press <span>~</span><sub>2</sub>, <span>*</span>, <span>%</span><sub>3</sub><br/>
        
        enter <span>[1,[1,1]]</span><sub>1</sub>, <span>[1,[1,1],[[1,1,1]];]</span><sub>2</sub>, press <span>*</span>, <span>%</span><sub>3</sub><br/>
        Caution: computation expensive! Could fail to finish,with error message.
</td></tr>
<tr><td> <span class="math">2^{n+1}\circ 2^{-n}=2</span></td>
    <td> 
          enter <span>[1,2,[1,2]]</span><sub>1</sub>, <span>[1,2]</span><sub>2</sub>, press <span>~</span><sub>2</sub>, <span>*</span>, <span>%</span><sub>3</sub><br/>
          enter <span>[1,2,[1,2],[1,2,[1,2]]]</span><sub>1</sub>, <span>[1,2,[1,2]]</span><sub>2</sub>, press <span>~</span><sub>2</sub>, <span>*</span> , <span>%</span><sub>3</sub><br/>
          Notice that <span class="math">2^n</span> corresponds to the number n as defined in set theory, e.g. <span class="math">2^3</span> = {{},{{}},{{},{{}}}}=[1,2,[1,2]]<br/>
          enter <span>2o2o2o2</span><sub>1</sub>, <span>2o2o2</span><sub>2</sub>, press <span>~</span><sub>2</sub>, <span>*</span> , <span>%</span><sub>3</sub><br/>
</td></tr>
</table>
After that, experiment for your own.
<h3>Some more details</h3>
Fractional trees have the general form
<div style="text-align: center;"><span class="math">\begin{Bmatrix}b_1,\dots,b_n \\ a_1,\dots,a_m\end{Bmatrix}</span></div> 
where those
a<sub>1</sub>,...,a<sub>m</sub>;b<sub>1</sub>,...,b<sub>n</sub>  are
again fractional trees. So they are built up recursively, starting
with 1. The order of the a<sub>i</sub> and the order of the b<sub>i</sub> does not matter. The text notation for the (above) fractional tree is
[a<sub>1</sub>,...,a<sub>m</sub>;b<sub>1</sub>,...,b<sub>n</sub>],
which can be quite unmanageable for bigger expression. For
[;b<sub>1</sub>,...,b<sub>n</sub>] we write short
[b<sub>1</sub>,...,b<sub>n</sub>]. The natural numbers are short for
[...[1]...], for example 4 is short for [[[1]]]. To handle empty
sequences in the graphical representation we write according with the rules
<div style="text-align: center;"><p>
<span class="math">1=[;]</span><br/>
<span class="math">\begin{Bmatrix}b_1,\dots,b_n\end{Bmatrix}=[;b_1,...,b_n]</span><br/>
<span class="math">\sim\begin{Bmatrix}a_1,\dots,a_m\end{Bmatrix}=[a_1,...,a_m;]</span><br/>
</p></div>
The fraction intention is expressed by

<div style="text-align: center;"><p><span class="math">\sim\{a_1,\dots,a_m\}\circ \{b_1,\dots,b_n\}=\begin{Bmatrix}b_1,\dots,b_n \\ a_1,\dots,a_m\end{Bmatrix}</span></p></div>

Verify the following laws by some examples<br/>
<div style="text-align: center;"><p>
 1oa = ao1 = a <br/>
 ao(~a) = (~a)oa = 1 <br/>
 ao(boc)=(aob)oc (associative)<br/>
 a*(b*c)=(a*b)*c <br/>
 a+(b+c)=b+(a+c) (left-commutative)<br/>
</p></div>
You see that 1,o,~ form a group. By further playing 

<ol>
<li>Find out how ~ (inversion) works! (easy)</li>
<li>Find out how the * (uncanceled multiplication) works! </li>
<li>Find out how % (canceling) works! (terrible) </li>
</ol>

The canceled multiplication aob is implemented differently from simply %(a*b), i.e. canceling the uncanceled multiplication, but they should yield the same result on canceled arguments.
As you have seen from the introductory examples you can also input expressions involving the given operations in the input field of every cell. The parser recognizes the same operations as written on the buttons,<br/> 
though be aware that parsing is not very robust. Note that expressions can become big very fast. And computations then rapidly increase in time, so the server will kill the process after some seconds and you retrieve an error page.
<p>
Fractional trees are a generalization of fractional numbers. If we call an algebraic structure (C,1,+,o,~) a <i>coppice</i> if (C,1,o,~) is a group and if (a+b)oc = (aoc) + (boc) then the fractional numbers are the free +-associative coppice and the fractional trees are the free +-left-commutative coppice (both generated by the empty set, because we have already the constant 1 in the signature).<br/> 
For a theoretical foundation look at my phd <a href="http://opus.kobv.de/ubp/volltexte/2007/1524/">Arborescent numbers and higher arithmetic operations</a>.
To discuss this application feel free to post in the thread <a href="http://math.eretrandre.org/mybb/showthread.php?tid=5">Fractional Tree Calculator</a> of the <a href="http://math.eretrandre.org/mybb/index.php">Eretrandre mathematics forum</a>.
</p>
<hr/>
<table width="100%"><tr>
<td align="left"><i>Last modified</i> ${modified}  GMT</td>
<td align="right"><i>Comments and suggestions to</i> bo198214 AT eretrandre DOT org</td>
</tr></table>
<p>
    <a href="http://validator.w3.org/check?uri=referer"><img
        src="https://www.w3.org/Icons/valid-xhtml10"
        alt="Valid XHTML 1.0 Transitional" height="31" width="88" /></a>
  </p>
</div>
''')


def button(title, name, value):
    return ('<td><input type="submit" title="%s" name="%s" value="%s">'
            '</input></td>' % (title, name, value))


def cell_html(i, result):
    """The table with the result and the buttons of cell i."""
    transfer = [
        button('transfer content to cell 1', 'toOne%d' % i, 'to1')
        if i != 0 else '',
        button('transfer content to cell 2', 'toTwo%d' % i, 'to2')
        if i != 1 else '',
        button('retrieve content from cell 1', 'fromOne%d' % i, 'as1')
        if i != 0 else '',
        button('retrieve content from cell 2', 'fromTwo%d' % i, 'as2')
        if i != 1 else '',
        button('retrieve content from cell 3', 'fromThree%d' % i, 'as3')
        if i > 2 else '']
    return CELL.substitute(
        i=i, number=i + 1,
        tex=html.escape(result[0]), simple=html.escape(result[1]),
        delete=button('delete this cell', 'delete%d' % i, 'x')
        if i > 2 else '',
        transfer=' '.join(transfer))


def page(params):
    cells, arrange = edit_cells(params)
    results = run_hugs(cells, arrange)
    shown = [cell_html(i, result) for i, result in enumerate(results)]

    explanation = params.get('showExplanation', '1') not in ('', '0')
    if params.get('toggleExplanation'):
        explanation = not explanation
    op = params.get('op', '')

    out = [HEAD.substitute(katex=KATEX, op=op if op in ('+', '*', 'o') else '?',
                           cell1=shown[0], cell2=shown[1], cell3=shown[2])]
    if len(shown) > 3:
        out.append('<table border="1">')
        for row in range(3, len(shown), 3):
            out.append('<tr>')
            for i in range(row, row + 3):
                out.append('<td>%s</td>\n'
                           % (shown[i] if i < len(shown) else ''))
            out.append('</tr>\n')
        out.append('</table>\n')
    out.append(FOOT.substitute(n=len(shown), showExplanation=int(explanation)))
    if explanation:
        modified = time.strftime('%Y-%m-%d %H:%M',
                                 time.gmtime(os.path.getmtime(__file__)))
        out.append(EXPLANATION.substitute(modified=modified))
    out.append('</body>\n</html>\n')
    return ''.join(out)


if __name__ == '__main__':
    text = page(read_params())
    sys.stdout.buffer.write(b'Content-type: text/html\n\n'
                            + text.encode('ascii', 'xmlcharrefreplace'))
