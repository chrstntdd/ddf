open Lib
module T = Test_support

let reason_t =
  let name = function
    | Guard.Root -> "Root"
    | Home -> "Home"
    | Cwd_or_ancestor -> "Cwd_or_ancestor"
    | Home_toplevel -> "Home_toplevel"
    | Git_root -> "Git_root"
    | Store_dir -> "Store_dir"
    | Contains_store -> "Contains_store"
  in
  Alcotest.testable (fun ppf r -> Format.pp_print_string ppf (name r)) ( = )

let check_reason name expected got =
  Alcotest.check (Alcotest.option reason_t) name expected got

let in_world f =
  T.with_tmp_dir (fun tmp ->
      let home = Filename.concat tmp "home" in
      let cwd = Filename.concat home "work/proj" in
      T.mkdir_p cwd;
      f ~tmp ~home ~cwd)

let guard ?(stores = []) ~home ~cwd path = Guard.check ~home ~cwd ~stores path
let mkgit dir = T.mkdir_p (Filename.concat dir ".git")

let test_root_is_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      check_reason "/" (Some Root) (guard ~home ~cwd "/"))

let test_home_is_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      check_reason "home" (Some Home) (guard ~home ~cwd home))

let test_home_given_through_a_symlink_is_still_blocked () =
  in_world (fun ~tmp ~home ~cwd ->
      let alias = Filename.concat tmp "home-alias" in
      Unix.symlink home alias;
      check_reason "real home" (Some Home) (guard ~home:alias ~cwd home))

let test_cwd_is_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      check_reason "cwd" (Some Cwd_or_ancestor) (guard ~home ~cwd cwd))

let test_every_ancestor_of_cwd_is_blocked () =
  in_world (fun ~tmp ~home ~cwd ->
      let work = Filename.dirname cwd in
      check_reason "parent" (Some Cwd_or_ancestor) (guard ~home ~cwd work);
      check_reason "above home" (Some Cwd_or_ancestor) (guard ~home ~cwd tmp))

let test_home_toplevel_directories_are_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      List.iter
        (fun name ->
          let path = Filename.concat home name in
          T.mkdir_p path;
          check_reason name (Some Home_toplevel) (guard ~home ~cwd path))
        [
          "Desktop";
          "Documents";
          "Downloads";
          "Library";
          "Movies";
          "Music";
          "Pictures";
          "Public";
          "Applications";
          ".ssh";
          ".config";
          ".local";
        ])

let test_other_home_children_are_not_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      let path = Filename.concat home "Projects" in
      T.mkdir_p path;
      check_reason "Projects" None (guard ~home ~cwd path);
      let nested = Filename.concat home "Documents/notes" in
      T.mkdir_p nested;
      check_reason "inside Documents" None (guard ~home ~cwd nested))

let test_git_repository_root_is_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd:_ ->
      let repo = Filename.concat home "old-clone" in
      mkgit repo;
      let cwd = Filename.concat home "elsewhere" in
      T.mkdir_p cwd;
      check_reason "repo" (Some Git_root) (guard ~home ~cwd repo))

let test_worktree_with_a_git_file_is_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      let tree = Filename.concat home "tree" in
      T.write_file (Filename.concat tree ".git") "gitdir: /somewhere\n";
      check_reason "worktree" (Some Git_root) (guard ~home ~cwd tree))

let test_subdirectory_inside_a_git_repo_is_not_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      let repo = Filename.concat home "repo" in
      mkgit repo;
      let sub = Filename.concat repo "src/lib" in
      T.mkdir_p sub;
      check_reason "sub" None (guard ~home ~cwd sub))

let test_store_root_and_anything_inside_it_are_blocked () =
  in_world (fun ~tmp ~home ~cwd ->
      let root = Filename.concat tmp "store" in
      let store = Store.of_root Env root in
      let item = Filename.concat store.graveyard "abc123/file" in
      T.write_file item "x";
      let stores = [ store ] in
      check_reason "root" (Some Store_dir) (guard ~stores ~home ~cwd root);
      check_reason "graveyard" (Some Store_dir)
        (guard ~stores ~home ~cwd store.graveyard);
      check_reason "item" (Some Store_dir) (guard ~stores ~home ~cwd item);
      check_reason "db" (Some Store_dir) (guard ~stores ~home ~cwd store.db))

let test_store_given_through_a_symlinked_path_is_still_blocked () =
  in_world (fun ~tmp ~home ~cwd ->
      let real = Filename.concat tmp "real" in
      T.mkdir_p (Filename.concat real "store");
      let alias = Filename.concat tmp "alias" in
      Unix.symlink real alias;
      let stores = [ Store.of_root Env (Filename.concat alias "store") ] in
      check_reason "realpath" (Some Store_dir)
        (guard ~stores ~home ~cwd (Filename.concat real "store")))

let test_a_sibling_of_a_store_is_not_blocked () =
  in_world (fun ~tmp ~home ~cwd ->
      let root = Filename.concat tmp "store" in
      let stores = [ Store.of_root Env root ] in
      let sibling = Filename.concat tmp "store-backup" in
      T.mkdir_p sibling;
      T.mkdir_p root;
      check_reason "sibling" None (guard ~stores ~home ~cwd sibling))

let test_directory_containing_a_ddf_directory_is_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      let project = Filename.concat home "project" in
      T.mkdir_p (Filename.concat project ".ddf");
      check_reason "project" (Some Contains_store) (guard ~home ~cwd project))

let test_directory_containing_a_file_named_ddf_is_not_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      let project = Filename.concat home "project" in
      T.write_file (Filename.concat project ".ddf") "file";
      check_reason "project" None (guard ~home ~cwd project))

let test_directory_above_a_store_root_is_blocked () =
  in_world (fun ~tmp ~home ~cwd ->
      let data = Filename.concat tmp "data" in
      let stores = [ Store.of_root Global (Filename.concat data "deep/ddf") ] in
      T.mkdir_p (Filename.concat data "deep/ddf");
      check_reason "data" (Some Contains_store) (guard ~stores ~home ~cwd data))

let test_symlink_to_home_is_not_blocked () =
  in_world (fun ~tmp ~home ~cwd ->
      let link = Filename.concat tmp "to-home" in
      Unix.symlink home link;
      check_reason "link" None (guard ~home ~cwd link))

let test_symlink_to_a_git_repo_is_not_blocked () =
  in_world (fun ~tmp ~home ~cwd ->
      let repo = Filename.concat tmp "repo" in
      mkgit repo;
      let link = Filename.concat tmp "to-repo" in
      Unix.symlink repo link;
      check_reason "link" None (guard ~home ~cwd link))

let test_symlink_to_a_store_or_a_store_holder_is_not_blocked () =
  in_world (fun ~tmp ~home ~cwd ->
      let project = Filename.concat tmp "project" in
      T.mkdir_p (Filename.concat project ".ddf");
      let stores = [ Store.of_root Local (Filename.concat project ".ddf") ] in
      let to_project = Filename.concat tmp "to-project" in
      let to_store = Filename.concat tmp "to-store" in
      Unix.symlink project to_project;
      Unix.symlink (Filename.concat project ".ddf") to_store;
      check_reason "to project" None (guard ~stores ~home ~cwd to_project);
      check_reason "to store" None (guard ~stores ~home ~cwd to_store))

let test_symlink_to_cwd_is_not_blocked () =
  in_world (fun ~tmp ~home ~cwd ->
      let link = Filename.concat tmp "to-cwd" in
      Unix.symlink cwd link;
      check_reason "link" None (guard ~home ~cwd link))

let test_sibling_of_cwd_is_not_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      let sibling = Filename.concat (Filename.dirname cwd) "other" in
      T.mkdir_p sibling;
      check_reason "sibling" None (guard ~home ~cwd sibling))

let test_child_of_cwd_is_not_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      let child = Filename.concat cwd "dist" in
      T.mkdir_p child;
      check_reason "child" None (guard ~home ~cwd child))

let test_missing_path_is_not_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      check_reason "missing" None
        (guard ~home ~cwd (Filename.concat cwd "no-such-thing")))

let test_regular_file_is_not_blocked () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      let file = Filename.concat cwd "a.txt" in
      T.write_file file "x";
      check_reason "file" None (guard ~home ~cwd file))

let test_home_that_is_a_git_repo_reports_home () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      mkgit home;
      check_reason "home" (Some Home) (guard ~home ~cwd home))

let test_cwd_that_is_a_git_repo_reports_cwd_or_ancestor () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      mkgit cwd;
      check_reason "cwd" (Some Cwd_or_ancestor) (guard ~home ~cwd cwd))

let test_home_toplevel_that_is_a_git_repo_reports_home_toplevel () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      let config = Filename.concat home ".config" in
      mkgit config;
      check_reason ".config" (Some Home_toplevel) (guard ~home ~cwd config))

let test_store_root_that_is_a_git_repo_reports_git_root () =
  in_world (fun ~tmp ~home ~cwd ->
      let root = Filename.concat tmp "store" in
      mkgit root;
      let stores = [ Store.of_root Env root ] in
      check_reason "store" (Some Git_root) (guard ~stores ~home ~cwd root))

let test_store_root_that_contains_a_ddf_directory_reports_store_dir () =
  in_world (fun ~tmp ~home ~cwd ->
      let root = Filename.concat tmp "store" in
      T.mkdir_p (Filename.concat root ".ddf");
      let stores = [ Store.of_root Env root ] in
      check_reason "store" (Some Store_dir) (guard ~stores ~home ~cwd root))

let test_git_repo_that_contains_a_ddf_directory_reports_git_root () =
  in_world (fun ~tmp:_ ~home ~cwd ->
      let repo = Filename.concat home "repo" in
      mkgit repo;
      T.mkdir_p (Filename.concat repo ".ddf");
      check_reason "repo" (Some Git_root) (guard ~home ~cwd repo))

let test_describe_returns_the_spec_text () =
  let check reason expected =
    Alcotest.(check string) expected expected (Guard.describe reason)
  in
  check Root "it is the filesystem root";
  check Home "it is your home directory";
  check Cwd_or_ancestor "it contains the current directory";
  check Home_toplevel "it is a top-level home directory";
  check Git_root "it is a git repository root";
  check Store_dir "it is a ddf store; use `ddf purge`";
  check Contains_store "it contains a ddf store"

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "Guard"
    [
      ( "reasons",
        [
          case "blocks the filesystem root" test_root_is_blocked;
          case "blocks the home directory" test_home_is_blocked;
          case "blocks home given through a symlink"
            test_home_given_through_a_symlink_is_still_blocked;
          case "blocks the current directory" test_cwd_is_blocked;
          case "blocks every ancestor of the current directory"
            test_every_ancestor_of_cwd_is_blocked;
          case "blocks each top-level home directory"
            test_home_toplevel_directories_are_blocked;
          case "blocks a git repository root"
            test_git_repository_root_is_blocked;
          case "blocks a worktree whose .git is a file"
            test_worktree_with_a_git_file_is_blocked;
          case "blocks a store root and anything inside it"
            test_store_root_and_anything_inside_it_are_blocked;
          case "blocks a store given through a symlinked path"
            test_store_given_through_a_symlinked_path_is_still_blocked;
          case "blocks a directory containing a .ddf directory"
            test_directory_containing_a_ddf_directory_is_blocked;
          case "blocks a directory above a store root"
            test_directory_above_a_store_root_is_blocked;
        ] );
      ( "allowed",
        [
          case "allows other children of home"
            test_other_home_children_are_not_blocked;
          case "allows a subdirectory inside a git repo"
            test_subdirectory_inside_a_git_repo_is_not_blocked;
          case "allows a sibling of a store"
            test_a_sibling_of_a_store_is_not_blocked;
          case "allows a directory containing a file named .ddf"
            test_directory_containing_a_file_named_ddf_is_not_blocked;
          case "allows a symlink to home" test_symlink_to_home_is_not_blocked;
          case "allows a symlink to a git repo"
            test_symlink_to_a_git_repo_is_not_blocked;
          case "allows a symlink to a store or a store holder"
            test_symlink_to_a_store_or_a_store_holder_is_not_blocked;
          case "allows a symlink to the current directory"
            test_symlink_to_cwd_is_not_blocked;
          case "allows a sibling of the current directory"
            test_sibling_of_cwd_is_not_blocked;
          case "allows a child of the current directory"
            test_child_of_cwd_is_not_blocked;
          case "allows a missing path" test_missing_path_is_not_blocked;
          case "allows a regular file" test_regular_file_is_not_blocked;
        ] );
      ( "order",
        [
          case "home that is a git repo reports Home"
            test_home_that_is_a_git_repo_reports_home;
          case "cwd that is a git repo reports Cwd_or_ancestor"
            test_cwd_that_is_a_git_repo_reports_cwd_or_ancestor;
          case
            "a top-level home directory that is a git repo reports \
             Home_toplevel"
            test_home_toplevel_that_is_a_git_repo_reports_home_toplevel;
          case "a store root that is a git repo reports Git_root"
            test_store_root_that_is_a_git_repo_reports_git_root;
          case "a store root containing .ddf reports Store_dir"
            test_store_root_that_contains_a_ddf_directory_reports_store_dir;
          case "a git repo containing .ddf reports Git_root"
            test_git_repo_that_contains_a_ddf_directory_reports_git_root;
        ] );
      ( "describe",
        [
          case "returns the spec text for every reason"
            test_describe_returns_the_spec_text;
        ] );
    ]
