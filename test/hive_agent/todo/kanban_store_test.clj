(ns hive-agent.todo.kanban-store-test
  "KanbanTodoStore over stub kanban handlers. The stubs answer the way
   hive-mcp's memory-kanban handlers do: an mcp-json envelope
   {:type \"text\" :text <json>}. No concrete var is redefined; the
   handlers are injected through `make-kanban-store`."
  (:require [basic-tools-mcp.todo-core :as todo]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.todo.kanban-store :as ks]))

(defn- mcp-json [x] {:type "text" :text (json/write-str x)})

(defn- stub-board
  "An in-memory kanban that speaks the memory-kanban handler contract.
   Returns {:handlers .. :board atom}."
  []
  (let [board (atom {})
        seq-n (atom 0)
        slim  (fn [{:keys [id title status priority]}]
                {:id id :title title :status status :priority priority})]
    {:board board
     :handlers
     {:list-slim (fn [{:keys [tags]}]
                   (let [want (set tags)]
                     (mcp-json (->> (vals @board)
                                    (filter #(every? (set (:tags %)) want))
                                    (sort-by :id)
                                    (mapv slim)))))
      :create    (fn [{:keys [title tags]}]
                   (let [id (str "t-" (swap! seq-n inc))]
                     (swap! board assoc id {:id id :title title :status "todo"
                                            :priority "medium" :tags (vec tags)})
                     (mcp-json {:id id :title title :status "todo"})))
      :get       (fn [{:keys [task_id]}]
                   (if-let [e (get @board task_id)]
                     (mcp-json e)
                     (mcp-json {:error "Entry not found by id" :id task_id})))
      :delete    (fn [{:keys [task_id]}]
                   (swap! board dissoc task_id)
                   (mcp-json {:deleted task_id}))
      :move      (fn [_] (mcp-json {}))}}))

(defn- items [& titles]
  (mapv (fn [t] {:content t :status :pending :activeForm t}) titles))

(defn- ok-val [res] (:ok res))

(deftest parse-list-response-reads-the-mcp-json-envelope
  (testing "an mcp-json text envelope holding a JSON array"
    (is (= [{:id "a" :title "x"}]
           (ks/parse-list-response (mcp-json [{:id "a" :title "x"}])))))
  (testing "legacy map shapes still read"
    (is (= [{:id "a"}] (ks/parse-list-response {:tasks [{:id "a"}]})))
    (is (= [{:id "b"}] (ks/parse-list-response {:entries [{:id "b"}]}))))
  (testing "errors, blanks and garbage read as no tasks"
    (is (= [] (ks/parse-list-response nil)))
    (is (= [] (ks/parse-list-response {:type "text" :text "not json"})))
    (is (= [] (ks/parse-list-response {:type "text" :text "{\"error\":\"x\"}" :isError true})))
    (is (= [] (ks/parse-list-response (mcp-json {:error "x"}))))))

(deftest write-replaces-the-previous-list
  (let [{:keys [board handlers]} (stub-board)
        store (ks/make-kanban-store handlers)]
    (todo/-write-todos! store "ag-1" (items "a" "b" "c"))
    (todo/-write-todos! store "ag-1" (items "d" "e"))
    (testing "the second write deletes the first batch"
      (is (= 2 (count @board)))
      (is (= #{"d" "e"} (set (map :title (vals @board))))))
    (testing "read returns the current list"
      (is (= ["d" "e"] (mapv :content (ok-val (todo/-read-todos store "ag-1"))))))
    (testing "the write reports the old list it replaced"
      (is (= ["d" "e"]
             (mapv :content (:old (ok-val (todo/-write-todos! store "ag-1" (items "f"))))))))))

(deftest writes-are-per-agent
  (let [{:keys [board handlers]} (stub-board)
        store (ks/make-kanban-store handlers)]
    (todo/-write-todos! store "ag-1" (items "a"))
    (todo/-write-todos! store "ag-2" (items "b"))
    (todo/-write-todos! store "ag-1" (items "c"))
    (is (= #{"b" "c"} (set (map :title (vals @board)))))))

(deftest clear-and-all-completed-empty-the-agent-list
  (let [{:keys [board handlers]} (stub-board)
        store (ks/make-kanban-store handlers)]
    (todo/-write-todos! store "ag-1" (items "a" "b"))
    (todo/-write-todos! store "ag-1" [{:content "a" :status :completed :activeForm "a"}])
    (is (empty? @board) "an all-completed write clears the list")
    (todo/-write-todos! store "ag-1" (items "x"))
    (is (= ["x"] (mapv :content (:cleared (ok-val (todo/-clear-todos! store "ag-1"))))))
    (is (empty? @board))))

(deftest list-agents-names-every-agent-with-todos
  (let [{:keys [handlers]} (stub-board)
        store (ks/make-kanban-store handlers)]
    (todo/-write-todos! store "ag-2" (items "a" "b"))
    (todo/-write-todos! store "ag-1" (items "c"))
    (is (= ["ag-1" "ag-2"] (ok-val (todo/-list-agents store))))))
