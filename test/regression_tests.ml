(* Regression tests that need more than the backend: they count the statements
   it runs, or change rows guardian has no function for. *)
open Caqti.Template.Request_type.Infix
module Guard = Guardian.Make (Role.Actor) (Role.Role) (Role.Target)

module Make (Database : Veins.Pools_sig.Sig) = struct
  open Guard

  (* The statements guardian ran through the pool. *)
  let count = ref 0

  module Counting = struct
    include
      Guardian_backend.Database.Of_veins
        (Database)
        (struct
          let default_role = Veins.Role.owner
        end)

    let query ~needs ctx fcn =
      incr count;
      query ~needs ctx fcn
    ;;
  end

  module Backend =
    Guardian_backend.Make (Role.Actor) (Role.Role) (Role.Target)
      (Guardian_backend.Database.Make (Counting))

  (* Every right guardian's statements need: the tests run as the owner. *)
  type all =
    [ `Read
    | `Write
    | `Schema
    ]

  let owner : all Veins.Role.t = Veins.Role.owner

  let ctx =
    Database.label_ctx
      ~role:owner
      (Veins.Database.label (Database.Config.database ()))
  ;;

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

  let create_actor () =
    let actor = Actor.create `User (Uuid.Actor.create ()) in
    let%lwt () = Backend.Actor.insert ~ctx actor |> Lwt.map get_ok in
    Lwt.return actor
  ;;

  let create_target model =
    let target = Target.create model (Uuid.Target.create ()) in
    let%lwt () = Backend.Target.insert ~ctx target |> Lwt.map get_ok in
    Lwt.return target
  ;;

  let grant permission =
    Backend.ActorPermission.insert ~ctx permission |> Lwt.map get_ok
  ;;

  let revoke permission =
    Backend.ActorPermission.delete ~ctx permission |> Lwt.map get_ok
  ;;

  let test_promote_invalidates_any_id _ () =
    let%lwt actor = create_actor () in
    let%lwt { Target.uuid; _ } = create_target `Article in
    let%lwt () =
      grant
        (ActorPermission.create_for_id actor.Actor.uuid Permission.Read uuid)
    in
    let can_read_any model =
      Backend.Repo.validate ~ctx ~any_id:true ~model Permission.Read actor
    in
    let check msg expected model =
      can_read_any model |> Lwt.map (Alcotest.(check bool) msg expected)
    in
    let%lwt () = check "article before" true `Article in
    let%lwt () = check "post before" false `Post in
    let%lwt () = Backend.Target.promote ~ctx uuid `Post in
    let%lwt () = check "article grant is gone" false `Article in
    check "post grant is visible" true `Post
  ;;

  let test_exclude_several_roles _ () =
    let%lwt { Target.uuid = target_uuid; _ } = create_target `Article in
    let%lwt reader = create_actor () in
    let%lwt editor = create_actor () in
    let%lwt admin = create_actor () in
    let%lwt target_author = create_actor () in
    let assign ?target_uuid role { Actor.uuid; _ } =
      Backend.ActorRole.upsert ~ctx (ActorRole.create ?target_uuid uuid role)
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
          Backend.ActorRole.find_actors_by_role ~ctx ~exclude (`Reader, scope)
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

  let test_find_all_of_entity _ () =
    let%lwt { Actor.uuid; _ } = create_actor () in
    let%lwt article = create_target `Article in
    let%lwt other_article = create_target `Article in
    let open ActorPermission in
    let on_article = create_for_id uuid Permission.Read article.Target.uuid in
    let on_other =
      create_for_id uuid Permission.Read other_article.Target.uuid
    in
    let on_model = create_for_model uuid Permission.Update `Article in
    let on_posts = create_for_model uuid Permission.Update `Post in
    let permissions = [ on_article; on_other; on_model; on_posts ] in
    let check msg entity expected =
      let%lwt found = Backend.ActorPermission.find_all_of_entity ~ctx entity in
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
    let%lwt () = Lwt_list.iter_s grant permissions in
    let%lwt () =
      check "granted, by model" model [ on_article; on_other; on_model ]
    in
    let%lwt () = check "granted, by id" id [ on_article; on_model ] in
    let%lwt () = Lwt_list.iter_s revoke permissions in
    let%lwt () = check "revoked, by model" model [] in
    check "revoked, by id" id []
  ;;

  let test_cached_validation_runs_no_query _ () =
    let%lwt actor = create_actor () in
    let%lwt { Target.uuid = target_uuid; _ } = create_target `Article in
    let validate ?any_id ?target_uuid ?model () =
      Backend.Repo.validate
        ~ctx
        ?any_id
        ?target_uuid
        ?model
        Permission.Read
        actor
      |> Lwt.map (fun (_ : bool) -> ())
    in
    let statements fcn =
      let before = !count in
      let%lwt () = fcn () in
      Lwt.return (!count - before)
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
    Veins.Dialect.request
      Caqti.Template.Request.Static
      (Caqti_type.string -->. Caqti_type.unit)
      (fun kind ->
         Format.asprintf
           "UPDATE guardian_targets SET mark_as_deleted = NOW() WHERE uuid = %s"
           (Guardian_backend.Dialect.uuid_value kind "?"))
  ;;

  let test_permissions_with_deleted_target _ () =
    let%lwt { Actor.uuid; _ } = create_actor () in
    let%lwt kept = create_target `Article in
    let%lwt deleted = create_target `Article in
    let%lwt () =
      [ kept; deleted ]
      |> Lwt_list.iter_s (fun target ->
        grant
          (ActorPermission.create_for_id
             uuid
             Permission.Read
             target.Target.uuid))
    in
    let%lwt () =
      Database.query
        ~needs:Veins.Need.none
        ctx
        (fun (module Connection : Caqti_lwt.CONNECTION) ->
           Connection.exec
             soft_delete_target_request
             (Uuid.Target.to_string deleted.Target.uuid))
    in
    let%lwt permissions = Backend.ActorRole.permissions_of_actor ~ctx uuid in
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

  let cases =
    let open Alcotest_lwt in
    [ ( "Regressions"
      , [ test_case
            "promote invalidates cached any_id validations"
            `Quick
            test_promote_invalidates_any_id
        ; test_case
            "exclude actors having any of several roles"
            `Quick
            test_exclude_several_roles
        ; test_case
            "find_all_of_entity: model-wide and revoked permissions"
            `Quick
            test_find_all_of_entity
        ; test_case
            "cached validations run no query"
            `Quick
            test_cached_validation_runs_no_query
        ; test_case
            "permissions_of_actor skips soft-deleted targets"
            `Quick
            test_permissions_with_deleted_target
        ] )
    ]
  ;;
end
