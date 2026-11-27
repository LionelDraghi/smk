-- -----------------------------------------------------------------------------
-- smk, the smart make (https://github.com/LionelDraghi/smk)
-- SPDX-FileCopyrightText: 2019, 2026 Lionel Draghi
-- SPDX-License-Identifier: Apache-2.0
-- -----------------------------------------------------------------------------

with GNAT.Directory_Operations;

package File_Utilities is

   Separator : constant Character := GNAT.Directory_Operations.Dir_Separator;
   -- To remove the dependency on GNAT, set it explicitly to '\' or '/'

   -- --------------------------------------------------------------------------
   function Short_Path (From_Dir : String;
                        To_File  : String;
                        Prefix   : String := "") return String;

   -- Short_Path gives a relative Path from From_Dir to To_File.
   --   If  From_Dir => "/home/tests/",
   --   and To_File  => "/home/tests/mysite/site/idx.txt"
   --   then Short_Path returns     "mysite/site/idx.txt"
   --
   --   If  From_Dir => "../tests/",
   --   and To_File  => "../tests/mysite/site/idx.txt"
   --   then Short_Path returns  "mysite/site/idx.txt"
   --
   -- - NOTE that if both dir & file are not absolute path, then we assume
   --   that both are rooted in the same directory, and both are resolved
   --   against the current directory before the walk: a relative ".." is a
   --   level only once resolved. So the two paths may carry ".." chains of
   --   different depths, e.g. From_Dir => "../../../docs/results" and
   --   To_File => "../docs/idx.txt".
   --
   -- - From_Dir may end with a Separator or not, meaning that
   --   both "/usr" and "/usr/" are OK.
   --   NB: devices like "C:" in "C:\Users" are not permitted.
   --
   -- - Prefix may be used if you want a specific current directory prefix.
   --   For instance, it may be set to '.' & Separator if you want a "./"
   --   prefix, or set to "$PWD" & Separator.
   --
   -- - From_Dir may be a parent, a sibling or a child of the To_File dir.
   --   If  From_Dir => "/home/tests/12/34",
   --   and To_File  => "/home/tests/idx.txt"
   --   then Short_Path returns "../../idx.txt"
   --
   -- - In short: the walk below is textual, it compares the two paths
   --   component by component. A pair of relative paths is resolved first
   --   (see above), which handles their ".." chains. What is not supported:
   --     * a pair mixing an absolute and a relative path, walked as given:
   --       only two relative paths are resolved, both or neither, since
   --       comparing a resolved path with an unresolved one would leave
   --       them with nothing in common;
   --     * a ".." embedded in the middle of a path ("../lionel/../lionel/"),
   --       walked component by component like anything else.
   --
   -- Exceptions:
   --   If From_Dir is not a To_File's parent, function
   --   Ada.Directories.Containing_Directory is used, and so Name_Error
   --   is raised if From_Dir does not allow the identification of
   --   an external file, and Use_Error is raised if From_Dir
   --   does not have a containing Directory.
   --

   -- --------------------------------------------------------------------------
   function Escape (Text : in String) return String;
   -- Bash-specific function that escapes the characters
   -- ' '
   -- & '"' & '#' & '$'
   -- & '&' & ''' & '('
   -- & ')' & '*' & ','
   -- & ';' & '<' & '>'
   -- & '?' & '[' & '\'
   -- & ']' & '^' & '`'
   -- & '{' & '|' & '}'
   -- in command lines pushed to the shell.
   -- Refer to the "Which characters need to be escaped when using Bash?"
   -- discussion on stackoverflow.com

end File_Utilities;
