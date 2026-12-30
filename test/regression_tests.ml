(* Regression tests that need more than the backend: they count the statements
   it runs, or change rows guardian has no function for. *)
open Caqti_request.Infix
module Guard = Guardian.Make (Role.Actor) (Role.Role) (Role.Target)

(* Counts the statements guardian runs through the pool. *)
module Counting (Database : Guardian_backend.Pools.Sig) = struct
  include Database

  let count = ref 0

  let counted fcn =
    incr count;
    fcn ()
  ;;

  let find ?ctx request input =
    counted (fun () -> Database.find ?ctx request input)
  ;;

  let find_opt ?ctx request input =
    counted (fun () -> Database.find_opt ?ctx request input)
  ;;

  let collect ?ctx request input =
    counted (fun () -> Database.collect ?ctx request input)
  ;;

  let exec ?ctx request input =
    counted (fun () -> Database.exec ?ctx request input)
  ;;
end

module Make
    (Database : sig
       include Guardian_backend.Pools.Sig

       val count : int ref
     end)
    (Backend : Guard.PersistenceSig) =
struct
  open Guard

  let get_ok = function
    | Ok x -> x
    | Error err -> Alcotest.failf "Unexpected error: %s" err
  ;;

  let testable_actor_uuids =
    Alcotest.(slist (testable Uuid.Actor.pp Uuid.Actor.equal))
      Uuid.Actor.compare
  ;;

  let testable_actor_permissions =
    Alcotest.(slist (testable ActorPermission.pp ActorPermission.equal))
      ActorPermission.compare
  ;;

  let create_actor ?ctx () =
    let actor = Actor.create `User (Uuid.Actor.create ()) in
    let%lwt () = Backend.Actor.insert ?ctx actor |> Lwt.map get_ok in
    Lwt.return actor
  ;;

  let create_target ?ctx model =
    let target = Target.create model (Uuid.Target.create ()) in
    let%lwt () = Backend.Target.insert ?ctx target |> Lwt.map get_ok in
    Lwt.return target
  ;;

  let grant ?ctx permission =
    Backend.ActorPermission.insert ?ctx permission |> Lwt.map get_ok
  ;;

  let revoke ?ctx permission =
    Backend.ActorPermission.delete ?ctx permission |> Lwt.map get_ok
  ;;

  let test_promote_invalidates_any_id ?ctx _ () =
    let%lwt actor = create_actor ?ctx () in
    let%lwt { Target.uuid; _ } = create_target ?ctx `Article in
    let%lwt () =
      grant
        ?ctx
        (ActorPermission.create_for_id actor.Actor.uuid Permission.Read uuid)
    in
    let can_read_any model =
      Backend.Repo.validate ?ctx ~any_id:true ~model Permission.Read actor
    in
    let check msg expected model =
      can_read_any model |> Lwt.map (Alcotest.(check bool) msg expected)
    in
    let%lwt () = check "article before" true `Article in
    let%lwt () = check "post before" false `Post in
    let%lwt () = Backend.Target.promote ?ctx uuid `Post in
    let%lwt () = check "article grant is gone" false `Article in
    check "post grant is visible" true `Post
  ;;

  let test_exclude_several_roles ?ctx _ () =
    let%lwt { Target.uuid = target_uuid; _ } = create_target ?ctx `Article in
    let%lwt reader = create_actor ?ctx () in
    let%lwt editor = create_actor ?ctx () in
    let%lwt admin = create_actor ?ctx () in
    let%lwt target_author = create_actor ?ctx () in
    let assign ?target_uuid role { Actor.uuid; _ } =
      Backend.ActorRole.upsert ?ctx (ActorRole.create ?target_uuid uuid role)
    in
    let actors = [ reader; editor; admin; target_author ] in
    let%lwt () = Lwt_list.iter_s (assign `Reader) actors in
    let%lwt () = Lwt_list.iter_s (assign ~target_uuid `Reader) actors in
    let%lwt () = assign `Editor editor in
    let%lwt () = assign `Admin admin in
    let%lwt () = assign ~target_uuid `Author target_author in
    let ours =
      CCList.filter (fun uuid ->
        CCList.exists (fun a -> Uuid.Actor.equal a.Actor.uuid uuid) actors)
    in
    let check msg exclude expected =
      [ None; Some target_uuid ]
      |> Lwt_list.iter_s (fun scope ->
        let%lwt found =
          Backend.ActorRole.find_actors_by_role ?ctx ~exclude (`Reader, scope)
        in
        Alcotest.check
          testable_actor_uuids
          msg
          (CCList.map (fun a -> a.Actor.uuid) expected)
          (ours found);
        Lwt.return_unit)
    in
    let%lwt () =
      check "one role" [ `Editor, None ] [ reader; admin; target_author ]
    in
    let%lwt () =
      check
        "several roles"
        [ `Editor, None; `Admin, None ]
        [ reader; target_author ]
    in
    check
      "model-wide and targeted roles"
      [ `Editor, None; `Author, Some target_uuid ]
      [ reader; admin ]
  ;;

  let test_find_all_of_entity ?ctx _ () =
    let%lwt { Actor.uuid; _ } = create_actor ?ctx () in
    let%lwt article = create_target ?ctx `Article in
    let%lwt other_article = create_target ?ctx `Article in
    let open ActorPermission in
    let on_article = create_for_id uuid Permission.Read article.Target.uuid in
    let on_other =
      create_for_id uuid Permission.Read other_article.Target.uuid
    in
    let on_model = create_for_model uuid Permission.Update `Article in
    let on_posts = create_for_model uuid Permission.Update `Post in
    let permissions = [ on_article; on_other; on_model; on_posts ] in
    let check msg entity expected =
      let%lwt found = Backend.ActorPermission.find_all_of_entity ?ctx entity in
      Alcotest.check
        testable_actor_permissions
        msg
        expected
        (CCList.filter
           (fun { actor_uuid; _ } -> Uuid.Actor.equal uuid actor_uuid)
           found);
      Lwt.return_unit
    in
    let model = TargetEntity.Model `Article in
    let id = TargetEntity.Id article.Target.uuid in
    let%lwt () = Lwt_list.iter_s (grant ?ctx) permissions in
    let%lwt () =
      check "granted, by model" model [ on_article; on_other; on_model ]
    in
    let%lwt () = check "granted, by id" id [ on_article; on_model ] in
    let%lwt () = Lwt_list.iter_s (revoke ?ctx) permissions in
    let%lwt () = check "revoked, by model" model [] in
    check "revoked, by id" id []
  ;;

  let test_cached_validation_runs_no_query ?ctx _ () =
    let%lwt actor = create_actor ?ctx () in
    let%lwt { Target.uuid = target_uuid; _ } = create_target ?ctx `Article in
    let validate ?any_id ?target_uuid ?model () =
      Backend.Repo.validate
        ?ctx
        ?any_id
        ?target_uuid
        ?model
        Permission.Read
        actor
      |> Lwt.map (fun (_ : bool) -> ())
    in
    let statements fcn =
      let before = !Database.count in
      let%lwt () = fcn () in
      Lwt.return (!Database.count - before)
    in
    let check msg fcn =
      let%lwt first = statements fcn in
      Alcotest.(check int) (msg ^ ": first validation") 1 first;
      let%lwt cached = statements fcn in
      Alcotest.(check int) (msg ^ ": cached validation") 0 cached;
      Lwt.return_unit
    in
    let model = `Article in
    let%lwt () =
      check "uuid and model" (fun () -> validate ~target_uuid ~model ())
    in
    let%lwt () = check "model" (fun () -> validate ~model ()) in
    let%lwt () =
      check "any id of a model" (fun () -> validate ~any_id:true ~model ())
    in
    (* only looks up the model, the validation is cached by the first check *)
    check "uuid" (fun () -> validate ~target_uuid ())
  ;;

  let soft_delete_target_request =
    {sql|
      UPDATE guardian_targets
      SET mark_as_deleted = NOW()
      WHERE uuid = UNHEX(REPLACE(?, '-', ''))
    |sql}
    |> Caqti_type.(string ->. unit)
  ;;

  let test_permissions_with_deleted_target ?ctx _ () =
    let%lwt { Actor.uuid; _ } = create_actor ?ctx () in
    let%lwt kept = create_target ?ctx `Article in
    let%lwt deleted = create_target ?ctx `Article in
    let%lwt () =
      [ kept; deleted ]
      |> Lwt_list.iter_s (fun target ->
        grant
          ?ctx
          (ActorPermission.create_for_id
             uuid
             Permission.Read
             target.Target.uuid))
    in
    let%lwt () =
      Database.exec
        ?ctx
        soft_delete_target_request
        (Uuid.Target.to_string deleted.Target.uuid)
    in
    let%lwt permissions = Backend.ActorRole.permissions_of_actor ?ctx uuid in
    Alcotest.(
      check
        (list (testable PermissionOnTarget.pp PermissionOnTarget.equal))
        "only the permission on the existing target"
        [ PermissionOnTarget.create
            ~target_uuid:kept.Target.uuid
            Permission.Read
            `Article
        ]
        permissions);
    Lwt.return_unit
  ;;

  let cases ?ctx () =
    let open Alcotest_lwt in
    [ ( "Regressions"
      , [ test_case
            "promote invalidates cached any_id validations"
            `Quick
            (test_promote_invalidates_any_id ?ctx)
        ; test_case
            "exclude actors having any of several roles"
            `Quick
            (test_exclude_several_roles ?ctx)
        ; test_case
            "find_all_of_entity: model-wide and revoked permissions"
            `Quick
            (test_find_all_of_entity ?ctx)
        ; test_case
            "cached validations run no query"
            `Quick
            (test_cached_validation_runs_no_query ?ctx)
        ; test_case
            "permissions_of_actor skips soft-deleted targets"
            `Quick
            (test_permissions_with_deleted_target ?ctx)
        ] )
    ]
  ;;
end
