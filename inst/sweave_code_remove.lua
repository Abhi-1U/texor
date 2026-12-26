-- A sample custom reader that just read Sweave code chunks.


-- For better performance we put these functions in local variables:
local P, S, R, Cf, Cc, Ct, V, Cs, Cg, Cb, B, C, Cmt =
  lpeg.P, lpeg.S, lpeg.R, lpeg.Cf, lpeg.Cc, lpeg.Ct, lpeg.V,
  lpeg.Cs, lpeg.Cg, lpeg.Cb, lpeg.B, lpeg.C, lpeg.Cmt

local spacechar = S(" \t")
local newline = P"\r"^-1 * P"\n"
local nonnewline = P(1) - S("\r\n")
local line_start = B(P"\n") + -B(1)
local line = nonnewline^1 * (newline + -P(1)) + newline
local verbatim_env = line_start
                        * spacechar^0
                        * P"\\begin{verbatim" * P"*"^-1 * P"}"
                        * (P(1) - (line_start * spacechar^0 * P"\\end{verbatim" * P"*"^-1 * P"}"))^0
                        * line_start
                        * spacechar^0
                        * P"\\end{verbatim" * P"*"^-1 * P"}"
                        * nonnewline^0
                        * (newline + -P(1))
local codeblockstart = line_start
                        * P"<<"
                        * spacechar^0 -- Ignore spaces
                        * C((nonnewline - (spacechar^0 * P">>="))^0) -- Capture attributes between << and >>=
                        * spacechar^0 -- Ignore spaces
                        * P">>="
                        * nonnewline^0
                        * newline
local codeblockend = line_start
                        * P"@"
                        * ((spacechar * nonnewline^0) + (P"%" * nonnewline^0))^-1
                        * (newline + -P(1))

-- Grammar
G = P{ "Pandoc",
    Pandoc = Ct(V"Block"^0) / pandoc.Pandoc;
    Block = V"CodeBlock"
            + V"Para";
    Para = C((verbatim_env + (line - V"CodeBlock"))^1)
            / function(text)
              return pandoc.RawBlock("latex", text)
            end;
    CodeBlock = codeblockstart
                * C((line - codeblockend)^0) -- Capture codes between << >>= and @
                * codeblockend
                / function(attributes, code) -- Return a CodeBlock with the captured attributes and codes
                  return pandoc.RawBlock("latex", "\\Rcodeplaceholder{}")
                  end;
}


function Reader(input, reader_options)
    return lpeg.match(G, tostring(input))
end