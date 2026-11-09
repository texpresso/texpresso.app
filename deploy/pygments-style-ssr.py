# The Pygments style `ssr` of ssrmint (https://github.com/affeldt-aist/ssrmint,
# ssrmint/__init__.py, SSRStyle), which minted-data.py adds to those of
# Pygments: emacs, with the colors of Proof General for the keywords that
# its lexer `ssr` (deploy/highlight-ssr.js) tells apart.
#
# Copyright (c) 2019, the respective authors
# All rights reserved.
#
# Redistribution and use in source and binary forms, with or without
# modification, are permitted provided that the following conditions are met:
#     * Redistributions of source code must retain the above copyright
#       notice, this list of conditions and the following disclaimer.
#     * Redistributions in binary form must reproduce the above copyright
#       notice, this list of conditions and the following disclaimer in the
#       documentation and/or other materials provided with the distribution.
#     * Neither the name of the <organization> nor the
#       names of its contributors may be used to endorse or promote products
#       derived from this software without specific prior written permission.
#
# THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
# ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
# WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
# DISCLAIMED. IN NO EVENT SHALL <COPYRIGHT HOLDER> BE LIABLE FOR ANY
# DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES
# (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
# LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND
# ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
# (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
# SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
from pygments.style import Style
from pygments.token import Comment, Operator, Keyword, Name, Number


class SSRStyle(Style):
    """
    adjust emacs stylesheet to look more like proof general with default emacs settings
    """

    default_style = "emacs"

    styles = {
        Comment:                "italic #228B22",               # forest green
        Operator:               '#696969',                      # dim gray
        Keyword:                "#0000AA",
        Keyword.Constant:       "#0000CD",                      # tactics (medium blue)
        Keyword.Type:           "#228B22",                      # sorts (forest green)
        Keyword.Namespace:      "#8B008B",                      # vernacular (dark magenta)
        Keyword.Pseudo:         "#EE0000",                      # terminators (red)
        Keyword.Reserved:       "#9400D3",                      # tacticals (dark violet)
        Number:                 "#191970",                      # midnight blue
        Name.Literal:           "#000000"                       # black
    }
