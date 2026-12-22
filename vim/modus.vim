vim9script

# Name:         Modus (Ghostty palette)
# Description:  Vim colorscheme using the palettes shipped with Ghostty.
#               background=light -> Modus Operandi
#               background=dark  -> Modus Vivendi
# License:      MIT License

hi clear
if exists('syntax_on')
  syntax reset
endif

g:colors_name = 'modus'

if &background ==# 'dark'
  g:terminal_ansi_colors = [
      '#000000', '#ff5f59', '#44bc44', '#d0bc00',
      '#2fafff', '#feacd0', '#00d3d0', '#a6a6a6',
      '#595959', '#ff7f9f', '#00c06f', '#fec43f',
      '#79a8ff', '#b6a0ff', '#6ae4b9', '#ffffff',
  ]

  # Syntax
  hi Comment guifg=#a6a6a6 guibg=NONE gui=italic ctermfg=7 ctermbg=NONE cterm=italic
  hi Constant guifg=#feacd0 guibg=NONE gui=NONE ctermfg=5 ctermbg=NONE cterm=NONE
  hi String guifg=#2fafff guibg=NONE gui=NONE ctermfg=4 ctermbg=NONE cterm=NONE
  hi Identifier guifg=#00d3d0 guibg=NONE gui=NONE ctermfg=6 ctermbg=NONE cterm=NONE
  hi Function guifg=#00d3d0 guibg=NONE gui=NONE ctermfg=6 ctermbg=NONE cterm=NONE
  hi Statement guifg=#b6a0ff guibg=NONE gui=NONE ctermfg=13 ctermbg=NONE cterm=NONE
  hi PreProc guifg=#ff7f9f guibg=NONE gui=NONE ctermfg=9 ctermbg=NONE cterm=NONE
  hi Type guifg=#6ae4b9 guibg=NONE gui=NONE ctermfg=14 ctermbg=NONE cterm=NONE
  hi Special guifg=#6ae4b9 guibg=NONE gui=NONE ctermfg=14 ctermbg=NONE cterm=NONE
  hi SpecialKey guifg=#a6a6a6 guibg=NONE gui=NONE ctermfg=7 ctermbg=NONE cterm=NONE
  hi Todo guifg=#feacd0 guibg=NONE gui=bold ctermfg=5 ctermbg=NONE cterm=bold
  hi Underlined guifg=#79a8ff guibg=NONE gui=underline ctermfg=12 ctermbg=NONE cterm=underline
  hi Ignore guifg=#595959 guibg=NONE gui=NONE ctermfg=8 ctermbg=NONE cterm=NONE
  hi Error guifg=#000000 guibg=#ff5f59 gui=NONE ctermfg=0 ctermbg=1 cterm=NONE
  hi Quote guifg=#00d3d0 guibg=NONE gui=NONE ctermfg=6 ctermbg=NONE cterm=NONE

  # Editor UI
  hi Normal guifg=#ffffff guibg=#000000 gui=NONE ctermfg=231 ctermbg=0 cterm=NONE
  hi NormalNC guifg=#ffffff guibg=#000000 gui=NONE ctermfg=231 ctermbg=0 cterm=NONE
  hi NormalFloat guifg=#ffffff guibg=#5a5a5a gui=NONE ctermfg=231 ctermbg=240 cterm=NONE
  hi FloatBorder guifg=#a6a6a6 guibg=#5a5a5a gui=NONE ctermfg=7 ctermbg=240 cterm=NONE
  hi FloatTitle guifg=#ffffff guibg=#5a5a5a gui=bold ctermfg=231 ctermbg=240 cterm=bold
  hi Terminal guifg=#ffffff guibg=#000000 gui=NONE ctermfg=231 ctermbg=0 cterm=NONE
  hi Cursor guifg=#000000 guibg=#ffffff gui=NONE ctermfg=0 ctermbg=231 cterm=NONE
  hi TermCursor guifg=#000000 guibg=#ffffff gui=NONE ctermfg=0 ctermbg=231 cterm=NONE
  hi CursorIM guifg=#000000 guibg=#ffffff gui=NONE ctermfg=0 ctermbg=231 cterm=NONE
  hi ColorColumn guifg=NONE guibg=#5a5a5a gui=NONE ctermfg=NONE ctermbg=240 cterm=NONE
  hi CursorColumn guifg=NONE guibg=#5a5a5a gui=NONE ctermfg=NONE ctermbg=240 cterm=NONE
  hi CursorLine guifg=NONE guibg=#5a5a5a gui=NONE ctermfg=NONE ctermbg=240 cterm=NONE
  hi CursorLineNr guifg=#ffffff guibg=#5a5a5a gui=bold ctermfg=231 ctermbg=240 cterm=bold
  hi LineNr guifg=#a6a6a6 guibg=NONE gui=NONE ctermfg=7 ctermbg=NONE cterm=NONE
  hi SignColumn guifg=#a6a6a6 guibg=NONE gui=NONE ctermfg=7 ctermbg=NONE cterm=NONE
  hi FoldColumn guifg=#a6a6a6 guibg=NONE gui=NONE ctermfg=7 ctermbg=NONE cterm=NONE
  hi Folded guifg=#6ae4b9 guibg=#000000 gui=italic ctermfg=14 ctermbg=0 cterm=italic
  hi EndOfBuffer guifg=#000000 guibg=NONE gui=NONE ctermfg=0 ctermbg=NONE cterm=NONE
  hi NonText guifg=#a6a6a6 guibg=NONE gui=NONE ctermfg=7 ctermbg=NONE cterm=NONE
  hi Whitespace guifg=#a6a6a6 guibg=NONE gui=NONE ctermfg=7 ctermbg=NONE cterm=NONE
  hi Conceal guifg=#a6a6a6 guibg=NONE gui=NONE ctermfg=7 ctermbg=NONE cterm=NONE
  hi MatchParen guifg=#000000 guibg=#00d3d0 gui=bold ctermfg=0 ctermbg=6 cterm=bold
  hi Visual guifg=#ffffff guibg=#5a5a5a gui=NONE ctermfg=231 ctermbg=240 cterm=NONE
  hi VisualNOS guifg=#ffffff guibg=#595959 gui=NONE ctermfg=231 ctermbg=8 cterm=NONE
  hi Search guifg=#000000 guibg=#44bc44 gui=NONE ctermfg=0 ctermbg=2 cterm=NONE
  hi IncSearch guifg=#000000 guibg=#fec43f gui=NONE ctermfg=0 ctermbg=11 cterm=NONE
  hi WildMenu guifg=#000000 guibg=#fec43f gui=bold ctermfg=0 ctermbg=11 cterm=bold
  hi ModeMsg guifg=#a6a6a6 guibg=NONE gui=bold ctermfg=7 ctermbg=NONE cterm=bold
  hi MoreMsg guifg=#44bc44 guibg=NONE gui=NONE ctermfg=2 ctermbg=NONE cterm=NONE
  hi Question guifg=#2fafff guibg=NONE gui=NONE ctermfg=4 ctermbg=NONE cterm=NONE
  hi ErrorMsg guifg=#000000 guibg=#ff5f59 gui=bold ctermfg=0 ctermbg=1 cterm=bold
  hi WarningMsg guifg=#fec43f guibg=NONE gui=bold ctermfg=11 ctermbg=NONE cterm=bold
  hi Title guifg=#2fafff guibg=NONE gui=bold ctermfg=4 ctermbg=NONE cterm=bold
  hi Directory guifg=#2fafff guibg=NONE gui=NONE ctermfg=4 ctermbg=NONE cterm=NONE
  hi VertSplit guifg=#a6a6a6 guibg=#000000 gui=NONE ctermfg=7 ctermbg=0 cterm=NONE
  hi Scrollbar guifg=NONE guibg=#595959 gui=NONE ctermfg=NONE ctermbg=8 cterm=NONE

  # Popup menu
  hi Pmenu guifg=#ffffff guibg=#5a5a5a gui=NONE ctermfg=231 ctermbg=240 cterm=NONE
  hi PmenuSel guifg=#000000 guibg=#79a8ff gui=bold ctermfg=0 ctermbg=12 cterm=bold
  hi PmenuSbar guifg=NONE guibg=#595959 gui=NONE ctermfg=NONE ctermbg=8 cterm=NONE
  hi PmenuThumb guifg=NONE guibg=#a6a6a6 gui=NONE ctermfg=NONE ctermbg=7 cterm=NONE

  # Status and tab lines
  hi StatusLine guifg=#ffffff guibg=#5a5a5a gui=NONE ctermfg=231 ctermbg=240 cterm=NONE
  hi StatusLineNC guifg=#ffffff guibg=#595959 gui=NONE ctermfg=231 ctermbg=8 cterm=NONE
  hi TabLine guifg=#ffffff guibg=#595959 gui=NONE ctermfg=231 ctermbg=8 cterm=NONE
  hi TabLineFill guifg=#ffffff guibg=#000000 gui=NONE ctermfg=231 ctermbg=0 cterm=NONE
  hi TabLineSel guifg=#000000 guibg=#79a8ff gui=bold ctermfg=0 ctermbg=12 cterm=bold
  hi ToolbarLine guifg=#a6a6a6 guibg=#000000 gui=NONE ctermfg=7 ctermbg=0 cterm=NONE
  hi ToolbarButton guifg=#000000 guibg=#79a8ff gui=bold ctermfg=0 ctermbg=12 cterm=bold

  # Spelling
  hi SpellBad guifg=#ff5f59 guibg=NONE guisp=#ff5f59 gui=undercurl ctermfg=1 ctermbg=NONE cterm=underline
  hi SpellCap guifg=#d0bc00 guibg=NONE guisp=#d0bc00 gui=undercurl ctermfg=3 ctermbg=NONE cterm=underline
  hi SpellLocal guifg=#2fafff guibg=NONE guisp=#2fafff gui=undercurl ctermfg=4 ctermbg=NONE cterm=underline
  hi SpellRare guifg=#44bc44 guibg=NONE guisp=#44bc44 gui=undercurl ctermfg=2 ctermbg=NONE cterm=underline

  # Diff
  hi DiffAdd guifg=#ffffff guibg=#5a5a5a gui=NONE ctermfg=231 ctermbg=240 cterm=NONE
  hi DiffChange guifg=#ffffff guibg=#595959 gui=NONE ctermfg=231 ctermbg=8 cterm=NONE
  hi DiffDelete guifg=#ff7f9f guibg=#5a5a5a gui=NONE ctermfg=9 ctermbg=240 cterm=NONE
  hi DiffText guifg=#000000 guibg=#a6a6a6 gui=bold ctermfg=0 ctermbg=7 cterm=bold
  hi diffFile guifg=#79a8ff guibg=NONE gui=bold ctermfg=12 ctermbg=NONE cterm=bold
  hi diffLine guifg=#a6a6a6 guibg=NONE gui=NONE ctermfg=7 ctermbg=NONE cterm=NONE
  hi diffIndexLine guifg=#00d3d0 guibg=NONE gui=NONE ctermfg=6 ctermbg=NONE cterm=NONE
  hi diffSubname guifg=#00d3d0 guibg=NONE gui=NONE ctermfg=6 ctermbg=NONE cterm=NONE

  # Common filetype accents
  hi jsObjectKey guifg=#feacd0 guibg=NONE gui=NONE ctermfg=5 ctermbg=NONE cterm=NONE
  hi jsObjectValue guifg=#b6a0ff guibg=NONE gui=NONE ctermfg=13 ctermbg=NONE cterm=NONE
  hi jsObjectProp guifg=#6ae4b9 guibg=NONE gui=NONE ctermfg=14 ctermbg=NONE cterm=NONE
  hi jsVariableDef guifg=#feacd0 guibg=NONE gui=NONE ctermfg=5 ctermbg=NONE cterm=NONE
  hi jsTemplateExpression guifg=#6ae4b9 guibg=NONE gui=NONE ctermfg=14 ctermbg=NONE cterm=NONE
  hi jsModuleKeyword guifg=#6ae4b9 guibg=NONE gui=NONE ctermfg=14 ctermbg=NONE cterm=NONE
  hi jsBraces guifg=#d0bc00 guibg=NONE gui=NONE ctermfg=3 ctermbg=NONE cterm=NONE
  hi jsBrackets guifg=#d0bc00 guibg=NONE gui=NONE ctermfg=3 ctermbg=NONE cterm=NONE
  hi jsParens guifg=#d0bc00 guibg=NONE gui=NONE ctermfg=3 ctermbg=NONE cterm=NONE
  hi jsFuncBraces guifg=#d0bc00 guibg=NONE gui=NONE ctermfg=3 ctermbg=NONE cterm=NONE
  hi jsFuncParens guifg=#d0bc00 guibg=NONE gui=NONE ctermfg=3 ctermbg=NONE cterm=NONE
  hi jsFuncArgs guifg=#d0bc00 guibg=NONE gui=NONE ctermfg=3 ctermbg=NONE cterm=NONE
else
  g:terminal_ansi_colors = [
      '#000000', '#a60000', '#006800', '#6f5500',
      '#0031a9', '#721045', '#005e8b', '#a6a6a6',
      '#595959', '#972500', '#00663f', '#884900',
      '#3548cf', '#531ab6', '#005f5f', '#595959',
  ]

  # Syntax
  hi Comment guifg=#595959 guibg=NONE gui=italic ctermfg=8 ctermbg=NONE cterm=italic
  hi Constant guifg=#721045 guibg=NONE gui=NONE ctermfg=5 ctermbg=NONE cterm=NONE
  hi String guifg=#0031a9 guibg=NONE gui=NONE ctermfg=4 ctermbg=NONE cterm=NONE
  hi Identifier guifg=#005e8b guibg=NONE gui=NONE ctermfg=6 ctermbg=NONE cterm=NONE
  hi Function guifg=#005e8b guibg=NONE gui=NONE ctermfg=6 ctermbg=NONE cterm=NONE
  hi Statement guifg=#531ab6 guibg=NONE gui=NONE ctermfg=13 ctermbg=NONE cterm=NONE
  hi PreProc guifg=#972500 guibg=NONE gui=NONE ctermfg=9 ctermbg=NONE cterm=NONE
  hi Type guifg=#005f5f guibg=NONE gui=NONE ctermfg=14 ctermbg=NONE cterm=NONE
  hi Special guifg=#005f5f guibg=NONE gui=NONE ctermfg=14 ctermbg=NONE cterm=NONE
  hi SpecialKey guifg=#595959 guibg=NONE gui=NONE ctermfg=8 ctermbg=NONE cterm=NONE
  hi Todo guifg=#721045 guibg=NONE gui=bold ctermfg=5 ctermbg=NONE cterm=bold
  hi Underlined guifg=#0031a9 guibg=NONE gui=underline ctermfg=4 ctermbg=NONE cterm=underline
  hi Ignore guifg=#a6a6a6 guibg=NONE gui=NONE ctermfg=7 ctermbg=NONE cterm=NONE
  hi Error guifg=#ffffff guibg=#a60000 gui=NONE ctermfg=231 ctermbg=1 cterm=NONE
  hi Quote guifg=#005e8b guibg=NONE gui=NONE ctermfg=6 ctermbg=NONE cterm=NONE

  # Editor UI
  hi Normal guifg=#000000 guibg=#ffffff gui=NONE ctermfg=0 ctermbg=231 cterm=NONE
  hi NormalNC guifg=#000000 guibg=#ffffff gui=NONE ctermfg=0 ctermbg=231 cterm=NONE
  hi NormalFloat guifg=#000000 guibg=#bdbdbd gui=NONE ctermfg=0 ctermbg=250 cterm=NONE
  hi FloatBorder guifg=#595959 guibg=#bdbdbd gui=NONE ctermfg=8 ctermbg=250 cterm=NONE
  hi FloatTitle guifg=#000000 guibg=#bdbdbd gui=bold ctermfg=0 ctermbg=250 cterm=bold
  hi Terminal guifg=#000000 guibg=#ffffff gui=NONE ctermfg=0 ctermbg=231 cterm=NONE
  hi Cursor guifg=#ffffff guibg=#000000 gui=NONE ctermfg=231 ctermbg=0 cterm=NONE
  hi TermCursor guifg=#ffffff guibg=#000000 gui=NONE ctermfg=231 ctermbg=0 cterm=NONE
  hi CursorIM guifg=#ffffff guibg=#000000 gui=NONE ctermfg=231 ctermbg=0 cterm=NONE
  hi ColorColumn guifg=NONE guibg=#bdbdbd gui=NONE ctermfg=NONE ctermbg=250 cterm=NONE
  hi CursorColumn guifg=NONE guibg=#bdbdbd gui=NONE ctermfg=NONE ctermbg=250 cterm=NONE
  hi CursorLine guifg=NONE guibg=#bdbdbd gui=NONE ctermfg=NONE ctermbg=250 cterm=NONE
  hi CursorLineNr guifg=#000000 guibg=#bdbdbd gui=bold ctermfg=0 ctermbg=250 cterm=bold
  hi LineNr guifg=#595959 guibg=NONE gui=NONE ctermfg=8 ctermbg=NONE cterm=NONE
  hi SignColumn guifg=#595959 guibg=NONE gui=NONE ctermfg=8 ctermbg=NONE cterm=NONE
  hi FoldColumn guifg=#595959 guibg=NONE gui=NONE ctermfg=8 ctermbg=NONE cterm=NONE
  hi Folded guifg=#005f5f guibg=#ffffff gui=italic ctermfg=14 ctermbg=231 cterm=italic
  hi EndOfBuffer guifg=#ffffff guibg=NONE gui=NONE ctermfg=231 ctermbg=NONE cterm=NONE
  hi NonText guifg=#595959 guibg=NONE gui=NONE ctermfg=8 ctermbg=NONE cterm=NONE
  hi Whitespace guifg=#595959 guibg=NONE gui=NONE ctermfg=8 ctermbg=NONE cterm=NONE
  hi Conceal guifg=#595959 guibg=NONE gui=NONE ctermfg=8 ctermbg=NONE cterm=NONE
  hi MatchParen guifg=#ffffff guibg=#005e8b gui=bold ctermfg=231 ctermbg=6 cterm=bold
  hi Visual guifg=#000000 guibg=#bdbdbd gui=NONE ctermfg=0 ctermbg=250 cterm=NONE
  hi VisualNOS guifg=#000000 guibg=#a6a6a6 gui=NONE ctermfg=0 ctermbg=7 cterm=NONE
  hi Search guifg=#ffffff guibg=#006800 gui=NONE ctermfg=231 ctermbg=2 cterm=NONE
  hi IncSearch guifg=#ffffff guibg=#884900 gui=NONE ctermfg=231 ctermbg=11 cterm=NONE
  hi WildMenu guifg=#ffffff guibg=#884900 gui=bold ctermfg=231 ctermbg=11 cterm=bold
  hi ModeMsg guifg=#595959 guibg=NONE gui=bold ctermfg=8 ctermbg=NONE cterm=bold
  hi MoreMsg guifg=#006800 guibg=NONE gui=NONE ctermfg=2 ctermbg=NONE cterm=NONE
  hi Question guifg=#0031a9 guibg=NONE gui=NONE ctermfg=4 ctermbg=NONE cterm=NONE
  hi ErrorMsg guifg=#ffffff guibg=#a60000 gui=bold ctermfg=231 ctermbg=1 cterm=bold
  hi WarningMsg guifg=#884900 guibg=NONE gui=bold ctermfg=11 ctermbg=NONE cterm=bold
  hi Title guifg=#0031a9 guibg=NONE gui=bold ctermfg=4 ctermbg=NONE cterm=bold
  hi Directory guifg=#0031a9 guibg=NONE gui=NONE ctermfg=4 ctermbg=NONE cterm=NONE
  hi VertSplit guifg=#595959 guibg=#ffffff gui=NONE ctermfg=8 ctermbg=231 cterm=NONE
  hi Scrollbar guifg=NONE guibg=#a6a6a6 gui=NONE ctermfg=NONE ctermbg=7 cterm=NONE

  # Popup menu
  hi Pmenu guifg=#000000 guibg=#bdbdbd gui=NONE ctermfg=0 ctermbg=250 cterm=NONE
  hi PmenuSel guifg=#ffffff guibg=#0031a9 gui=bold ctermfg=231 ctermbg=4 cterm=bold
  hi PmenuSbar guifg=NONE guibg=#a6a6a6 gui=NONE ctermfg=NONE ctermbg=7 cterm=NONE
  hi PmenuThumb guifg=NONE guibg=#595959 gui=NONE ctermfg=NONE ctermbg=8 cterm=NONE

  # Status and tab lines
  hi StatusLine guifg=#000000 guibg=#bdbdbd gui=NONE ctermfg=0 ctermbg=250 cterm=NONE
  hi StatusLineNC guifg=#000000 guibg=#a6a6a6 gui=NONE ctermfg=0 ctermbg=7 cterm=NONE
  hi TabLine guifg=#000000 guibg=#a6a6a6 gui=NONE ctermfg=0 ctermbg=7 cterm=NONE
  hi TabLineFill guifg=#000000 guibg=#ffffff gui=NONE ctermfg=0 ctermbg=231 cterm=NONE
  hi TabLineSel guifg=#ffffff guibg=#0031a9 gui=bold ctermfg=231 ctermbg=4 cterm=bold
  hi ToolbarLine guifg=#595959 guibg=#ffffff gui=NONE ctermfg=8 ctermbg=231 cterm=NONE
  hi ToolbarButton guifg=#ffffff guibg=#0031a9 gui=bold ctermfg=231 ctermbg=4 cterm=bold

  # Spelling
  hi SpellBad guifg=#a60000 guibg=NONE guisp=#a60000 gui=undercurl ctermfg=1 ctermbg=NONE cterm=underline
  hi SpellCap guifg=#6f5500 guibg=NONE guisp=#6f5500 gui=undercurl ctermfg=3 ctermbg=NONE cterm=underline
  hi SpellLocal guifg=#0031a9 guibg=NONE guisp=#0031a9 gui=undercurl ctermfg=4 ctermbg=NONE cterm=underline
  hi SpellRare guifg=#006800 guibg=NONE guisp=#006800 gui=undercurl ctermfg=2 ctermbg=NONE cterm=underline

  # Diff
  hi DiffAdd guifg=#000000 guibg=#bdbdbd gui=NONE ctermfg=0 ctermbg=250 cterm=NONE
  hi DiffChange guifg=#000000 guibg=#a6a6a6 gui=NONE ctermfg=0 ctermbg=7 cterm=NONE
  hi DiffDelete guifg=#a60000 guibg=#bdbdbd gui=NONE ctermfg=1 ctermbg=250 cterm=NONE
  hi DiffText guifg=#000000 guibg=#bdbdbd gui=bold ctermfg=0 ctermbg=250 cterm=bold
  hi diffFile guifg=#0031a9 guibg=NONE gui=bold ctermfg=4 ctermbg=NONE cterm=bold
  hi diffLine guifg=#595959 guibg=NONE gui=NONE ctermfg=8 ctermbg=NONE cterm=NONE
  hi diffIndexLine guifg=#005e8b guibg=NONE gui=NONE ctermfg=6 ctermbg=NONE cterm=NONE
  hi diffSubname guifg=#005e8b guibg=NONE gui=NONE ctermfg=6 ctermbg=NONE cterm=NONE

  # Common filetype accents
  hi jsObjectKey guifg=#721045 guibg=NONE gui=NONE ctermfg=5 ctermbg=NONE cterm=NONE
  hi jsObjectValue guifg=#531ab6 guibg=NONE gui=NONE ctermfg=13 ctermbg=NONE cterm=NONE
  hi jsObjectProp guifg=#005f5f guibg=NONE gui=NONE ctermfg=14 ctermbg=NONE cterm=NONE
  hi jsVariableDef guifg=#721045 guibg=NONE gui=NONE ctermfg=5 ctermbg=NONE cterm=NONE
  hi jsTemplateExpression guifg=#005f5f guibg=NONE gui=NONE ctermfg=14 ctermbg=NONE cterm=NONE
  hi jsModuleKeyword guifg=#005f5f guibg=NONE gui=NONE ctermfg=14 ctermbg=NONE cterm=NONE
  hi jsBraces guifg=#6f5500 guibg=NONE gui=NONE ctermfg=3 ctermbg=NONE cterm=NONE
  hi jsBrackets guifg=#6f5500 guibg=NONE gui=NONE ctermfg=3 ctermbg=NONE cterm=NONE
  hi jsParens guifg=#6f5500 guibg=NONE gui=NONE ctermfg=3 ctermbg=NONE cterm=NONE
  hi jsFuncBraces guifg=#6f5500 guibg=NONE gui=NONE ctermfg=3 ctermbg=NONE cterm=NONE
  hi jsFuncParens guifg=#6f5500 guibg=NONE gui=NONE ctermfg=3 ctermbg=NONE cterm=NONE
  hi jsFuncArgs guifg=#6f5500 guibg=NONE gui=NONE ctermfg=3 ctermbg=NONE cterm=NONE
endif

# Links
hi! link Boolean Constant
hi! link Character Constant
hi! link Conditional Statement
hi! link Define PreProc
hi! link Delimiter Special
hi! link Exception Statement
hi! link Float Constant
hi! link Include PreProc
hi! link Keyword Statement
hi! link Label Statement
hi! link Macro PreProc
hi! link Number Constant
hi! link Operator Statement
hi! link PreCondit PreProc
hi! link Repeat Statement
hi! link SpecialChar Special
hi! link SpecialComment Special
hi! link StorageClass Type
hi! link Structure Type
hi! link Tag Special
hi! link Typedef Type
hi! link debugBreakpoint SignColumn
hi! link debugPC SignColumn
hi! link lCursor Cursor
hi! link Added diffAdded
hi! link Changed diffChanged
hi! link Removed diffRemoved
hi! link LineNrAbove LineNr
hi! link LineNrBelow LineNr
hi! link CursorLineFold FoldColumn
hi! link CursorLineSign SignColumn
hi! link StatusLineTerm StatusLine
hi! link StatusLineTermNC StatusLineNC
hi! link CurSearch IncSearch
hi! link QuickFixLine Search
hi! link PmenuKind Pmenu
hi! link PmenuKindSel PmenuSel
hi! link PmenuExtra Pmenu
hi! link PmenuExtraSel PmenuSel
hi! link PmenuMatch Pmenu
hi! link PmenuMatchSel PmenuSel
hi! link MessageWindow WarningMsg
hi! link PopupNotification WarningMsg
hi! link PopupSelected PmenuSel
hi! link WinSeparator VertSplit
hi! link diffAdded DiffAdd
hi! link diffRemoved DiffDelete
hi! link diffChanged DiffChange
hi! link diffOldFile DiffDelete
hi! link diffNewFile DiffAdd
