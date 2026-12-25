---
layout: default
title: hhpc
rank: 3
---

# The `hhpc` command

`hhpc` stands for HHP command line interface. It supports the following subcommands:

<dl>
<dt>hhpc list</dt>
<dd>Displays a list of modules</dd>
<dt>hhpc lang</dt>
<dd>Displays a list of language extensions</dd>
<dt>hhpc flag</dt>
<dd>Displays a list of GHC flags</dd>
<dt>hhpc browse [&lt;package&gt;:]&lt;module&gt;</dt>
<dd>Displays symbols of &lt;module&gt;</dd>
<dt>hhpc check &lt;HaskellFile&gt;</dt>
<dd>Checks syntax with GHC. The exit code is 1 if there are errors, and 0 if there are only warnings.</dd>
<dt>hhpc expand &lt;HaskellFile&gt;</dt>
<dd>Expands Template Haskell</dd>
<dt>hhpc debug</dt>
<dd>Displays debug information for the current directory</dd>
<dt>hhpc info &lt;HaskellFile&gt; &lt;expression&gt;</dt>
<dd>Displays information about the expression</dd>
<dt>hhpc type &lt;HaskellFile&gt; &lt;line-no&gt; &lt;column-no&gt;</dt>
<dd>Displays the types of all expressions including the expression</dd>
<dt>hhpc find &lt;symbol&gt;</dt>
<dd>Finds all module names exporting &lt;symbol&gt;</dd>
<dt>hhpc lint &lt;HaskellFile&gt;</dt>
<dd>Checks syntax with HLint</dd>
<dt>hhpc root</dt>
<dd>Finds the root directory of the project for the current directory</dd>
<dt>hhpc doc &lt;module&gt;</dt>
<dd>Finds the HTML documentation for the module</dd>
<dt>hhpc boot</dt>
<dd>Displays boot information for the Emacs front-end</dd>
<dt>hhpc version</dt>
<dd>Displays the version of hhpc</dd>
<dt>hhpc help</dt>
<dd>Displays help messages</dd>
</dl>
