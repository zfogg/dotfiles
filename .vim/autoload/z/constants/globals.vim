" autoload/z/constants/globals
scriptencoding utf-8


func! z#constants#globals#Ft()
  let g:zft = {
      \'py':     ['python', 'python3'],
      \'js':     ['javascript'],
      \'jsx':    ['javascript.jsx', 'javascriptreact'],
      \'ts':     ['typescript'],
      \'tsx':    ['typescript.tsx', 'typescriptreact'],
      \'cx':     ['c', 'cpp', 'objc', 'objcpp', 'ch', 'm', 'mm', 'h', 'hpp'],
      \'jinja':  ['jinja', 'jinja.html', 'sls'],
      \'markup': ['xml', 'html', 'jinja.html', 'xhtml', 'svg'],
      \'styles': ['css', 'sass', 'scss', 'less', 'stylus'],
      \'jade':   ['jade', 'pug'],
      \'image':  ['jpg', 'jpeg', 'gif', 'png', 'ico'],
      \'config': ['toml', 'yaml', 'yml', 'json', 'jsonc', 'json5', 'markdown', 'md', 'apiblueprint', 'ini', 'cfg', 'conf', 'env'],
      \'scpt':   ['applescript', 'osascript'],
      \'clj':    ['clojure', 'clojurescript'],
      \'sql':    ['sql', 'pgsql', 'mysql', 'plsql'],
      \'vim':    ['vim', 'vimscript'],
      \'rs':     ['rust'],
      \'php':    ['php', 'php3', 'php4', 'php5', 'phtml'],
      \'twig':   ['twig', 'html.twig'],
      \'stylus': ['stylus'],
      \'smali':  ['smali'],
      \'go':     ['go', 'gomod', 'gosum'],
      \'lua':    ['lua'],
      \'shell':  ['sh', 'bash', 'zsh', 'fish', 'ksh', 'csh', 'tcsh'],
      \'docker': ['dockerfile', 'Dockerfile', 'docker-compose.yml', 'docker-compose.yaml'],
      \'make':   ['makefile', 'Makefile', 'make', 'mk', 'mak'],
      \'java':   ['java', 'jsp', 'jspx'],
      \'kotlin': ['kotlin', 'kt', 'kts'],
      \'swift':  ['swift'],
      \'ruby':   ['ruby', 'rb', 'erb', 'rake', 'gemspec'],
      \'perl':   ['perl', 'pl', 'pm'],
      \'elixir': ['elixir', 'ex', 'exs'],
      \'erlang': ['erlang', 'erl', 'hrl'],
      \'scala':  ['scala', 'sc'],
      \'haskell': ['haskell', 'hs', 'lhs'],
      \'zig':    ['zig'],
      \'nim':    ['nim', 'nims'],
      \'crystal': ['crystal', 'cr'],
      \'julia':  ['julia', 'jl'],
      \'r':      ['r', 'R', 'Rmd', 'rmd'],
      \'matlab': ['matlab'],
      \'terraform': ['terraform', 'tf', 'tfvars', 'hcl'],
      \'ansible': ['ansible', 'yaml.ansible'],
      \'graphql': ['graphql', 'gql'],
      \'proto':  ['proto', 'protobuf'],
      \'solidity': ['solidity', 'sol'],
      \'vyper':  ['vyper', 'vy'],
  \}
  return g:zft
endfunc

func! z#constants#globals#ConfigPaths()
    " g:mvvar =~# escape('s:\i+(_(l|f|r))?', '+()|?')
        " g:myvar_l  (l)ocal path basename
        " g:myvar_f  (f)ully resolved links (expanded vars)
        " g:myvar_r  (r)elative to $HOME (un-expanded vars)

    " dir/ ~/.dotfiles/ 'g:dotfiles'
    let g:dotfiles_l = '.dotfiles'
    let g:dotfiles   = fnamemodify(exists($DOTFILES) ? $DOTFILES : g:dotfiles_l, ':~')
    let g:dotfiles_f = expand(g:dotfiles)
    let g:dotfiles_r = fnamemodify(g:dotfiles, ':~')

    " dir/ ~/.vim/ 'g:dotvim'
    "let g:dotvim_l   = '.vim'
    "let g:dotvim     = exists($DOTVIM)               ? $DOTVIM   : g:dotfiles.'/'.g:dotvim_l
    let g:dotvim     = stdpath('config')
    let g:dotvim_f   = expand(g:dotvim)
    let g:dotvim_r   = fnamemodify(g:dotvim,   ':~')

    " file ~/.vim/init.vim 'g:myvimrc'
    "let g:myvimrc_l = 'init.vim'
    let g:myvimrc_l = 'init.lua'
    let g:myvimrc   = g:dotvim  .'/'.g:myvimrc_l
    let g:myvimrc_f = g:dotvim_f.'/'.g:myvimrc_l
    let g:myvimrc_r = g:dotvim_r.'/'.g:myvimrc_l
endfunc


func! s:InstallProvider(packages, command) abort
  echom 'Installing Neovim tooling: '.a:packages
  let l:output = system(a:command)
  if v:shell_error
    echohl WarningMsg
    echom 'Could not install '.a:packages.': '.trim(l:output)
    echohl None
  endif
endfunc


func! z#constants#globals#Python() abort
  if exists('g:python3_host_prog') || get(g:, 'loaded_python3_provider', 1) == 0
    return
  endif
  let l:host = exepath('pynvim-python')
  if empty(l:host) && executable('uv')
    let l:bin = trim(system(['uv', 'tool', 'dir', '--bin']))
    if v:shell_error == 0
      let l:host = l:bin.(has('win32') ? '/pynvim-python.exe' : '/pynvim-python')
      if !executable(l:host)
        if has('nvim-0.12') && !empty(luaeval("require('vim.provider.python').detect_by_module('neovim')"))
          return
        endif
        call s:InstallProvider('pynvim', ['uv', 'tool', 'install', '--upgrade', 'pynvim>=0.6'])
      endif
    endif
  endif
  if !empty(l:host) && executable(l:host)
    let g:python3_host_prog = l:host
  endif
endfunc


func! s:NodeHost(prefix) abort
  let l:cli = '/node_modules/neovim/bin/cli.js'
  let l:shims = [exepath('neovim-node-host')]
  if !empty($BREW)
    call add(l:shims, expand($BREW).'/bin/neovim-node-host')
  endif
  if !empty($NODE_VERSION_LATEST)
    call add(l:shims, expand($NODE_VERSION_LATEST).'/bin/neovim-node-host')
  endif
  let l:dirs = [a:prefix]
  for l:shim in filter(l:shims, {_, path -> !empty(path)})
    if !has('win32')
      let l:resolved = resolve(l:shim)
      if l:resolved =~# '\.js$' && filereadable(l:resolved)
        return l:resolved
      endif
    endif
    call add(l:dirs, fnamemodify(l:shim, ':h'))
    call add(l:dirs, fnamemodify(l:shim, ':h:h').'/lib')
  endfor
  for l:dir in l:dirs
    if filereadable(l:dir.l:cli)
      return l:dir.l:cli
    endif
  endfor
  return ''
endfunc


func! z#constants#globals#Nodejs() abort
  let l:prefix = stdpath('data').'/providers/npm'
  let l:bin = l:prefix.'/node_modules/.bin'
  let l:tsc = l:bin.(has('win32') ? '/tsc.cmd' : '/tsc')
  let l:needs_host = !exists('g:node_host_prog') && get(g:, 'loaded_node_provider', 1) != 0
  let l:host = l:needs_host ? s:NodeHost(l:prefix) : ''
  let l:packages = []
  if l:needs_host && empty(l:host)
    call add(l:packages, 'neovim')
  endif
  if !executable('tsc') && !executable(l:tsc)
    call add(l:packages, 'typescript')
  endif
  if !empty(l:packages) && executable('node') && executable('npm')
    call s:InstallProvider(join(l:packages, ', '),
          \ ['npm', 'install', '--global=false', '--prefix', l:prefix, '--no-audit', '--no-fund'] + l:packages)
  endif
  if l:needs_host
    let l:host = empty(l:host) ? s:NodeHost(l:prefix) : l:host
    if !empty(l:host)
      let g:node_host_prog = l:host
    endif
  endif
  if !executable('tsc') && executable(l:tsc)
    let $PATH .= (has('win32') ? ';' : ':').l:bin
  endif
endfunc


func! z#constants#globals#Ruby() abort
  if exists('g:ruby_host_prog') || get(g:, 'loaded_ruby_provider', 1) == 0
    return
  endif
  let l:name = has('win32') ? 'neovim-ruby-host.bat' : 'neovim-ruby-host'
  let l:scoop = empty($SCOOP) ? $USERPROFILE.'/scoop' : $SCOOP
  let l:scoop_ruby = l:scoop.'/apps/ruby/current'
  if has('win32') && !executable('ruby') && executable(l:scoop_ruby.'/bin/ruby.exe')
    let $PATH .= ';'.l:scoop_ruby.'/bin'
  endif
  let l:bin = stdpath('data').'/providers/ruby/bin'
  let l:host = l:bin.'/'.l:name
  let l:hosts = [exepath(l:name), expand('~/.gem/bin/').l:name, l:host]
  if has('win32')
    call add(l:hosts, l:scoop_ruby.'/gems/bin/'.l:name)
  endif
  for l:existing in l:hosts
    if !empty(l:existing) && executable(l:existing)
      let g:ruby_host_prog = l:existing
      return
    endif
  endfor
  if executable('ruby')
    call s:InstallProvider('the neovim Ruby gem',
          \ ['ruby', '-S', 'gem', 'install', '--user-install', '--bindir', l:bin, '--no-document', 'neovim'])
    if executable(l:host)
      let g:ruby_host_prog = l:host
    endif
  endif
endfunc


func! z#constants#globals#Rustc_path()
  if executable('rustup')
    let s:rustc_path = system('rustup which rustc | xargs printf')
  else
    let s:rustc_path = exepath('rustc')
  endif
  if !executable(s:rustc_path)
    echom 'Z:NotFound rustup|rustc - '.s:rustc_path
  endif
  return s:rustc_path
endfunc

