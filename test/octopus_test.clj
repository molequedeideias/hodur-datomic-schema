(ns octopus-test
  (:require [clojure.test :refer :all]
            [hodur-engine.octopus :as engine]
            [hodur-datomic-schema.octopus :as datomic]
            [hodur-datomic-schema.core :as datomic-core]
            [com.rpl.specter :refer :all]
            [midje.sweet :refer :all]
            [matcher-combinators.midje :refer [match throws-match]]
            [matcher-combinators.matchers :as mt]
            [clojure.set :as set]))


(defn ^:private schema->datomic [s]
  (-> s
      engine/init-schema
      datomic/schema))

(defn ^:private schema->datomic-core [s]
  (-> s
      engine/init-schema
      datomic-core/schema))

(defn ^:private capturar-ex-data
  "Executa o thunk e devolve o ex-data da ExceptionInfo lançada (nil se não lançar)."
  [thunk]
  (try (thunk) nil
       (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest test-expansion-comportamento-core
  "Alguns comportamento padrão para entendimento. Lembrar que o plugfin datomic normal gera um unico vetr de transacoes"
  (facts "sobre o comportamento dos tags-recursives"
         (let [s (schema->datomic-core '[^{:datomic/index true}
                                         default
                                         ^{:datomic/tag-recursive  true
                                           :spec/tag-recursive     true
                                           :graphviz/tag-recursive true}

                                         Workflow
                                         [^{:type                                 Estados-workflow, :cardinality 1, :optional false
                                            :model.attr/persiste-estado-workflow? true
                                            :doc                                  "Estado da máquina de estados associada à entidade"} status
                                          ^{:type String, :cardinality 1, :optional false,
                                            :doc  "Identificador do workflow - namespace completo"} ident
                                          ^EmploymentType employment-type]


                                         ^{:enum               true
                                           :model.attr/dominio :enum/teste}

                                         EmploymentType
                                         [FULL_TIME
                                          ^{:doc "Documented enum"}
                                          PART_TIME]

                                         ^{:enum               true
                                           :model.attr/dominio :enum/estado-do-workflow}
                                         Estados-workflow
                                         [ACEITO]])]
           (fact "o datomic-recursive não é aplicado nos enums...."
                 (set/difference #{:employment-type/full-time :employment-type/part-time :estados-workflow/aceito}
                                 (set (select [ALL :db/ident] s)))
                 => #{:employment-type/full-time :employment-type/part-time :estados-workflow/aceito})))

  (facts "sobre a gerencia dos enums prorpiamente ditos. Noteque neste exemplo já coloquei o :datomic/tag como default"
         (let [s (schema->datomic-core '[^{:datomic/index true
                                           :datomic/tag   true}
                                         default
                                         ^{:datomic/tag-recursive  true
                                           :spec/tag-recursive     true
                                           :graphviz/tag-recursive true}


                                         Workflow
                                         [^{:type                                 Estados-workflow, :cardinality 1, :optional false
                                            :model.attr/persiste-estado-workflow? true
                                            :doc                                  "Estado da máquina de estados associada à entidade"} status
                                          ^{:type String, :cardinality 1, :optional false,
                                            :doc  "Identificador do workflow - namespace completo"} ident
                                          ^EmploymentType employment-type]

                                         ^{:enum               true
                                           :model.attr/dominio :enum/teste}

                                         EmploymentType
                                         [FULL_TIME
                                          ^{:doc "Documented enum"}
                                          PART_TIME]

                                         ^{:enum               true
                                           :model.attr/dominio :enum/estado-do-workflow}
                                         Estados-workflow
                                         [ACEITO]])]
           (fact "o datomic/tag default é aplicado.."
                 (set/difference #{:employment-type/full-time :employment-type/part-time :estados-workflow/aceito}
                                 (set (select [ALL :db/ident] s)))
                 => #{})))

  (facts "... as os enums são gerados apenas se algum campo os referencia.
  Neste exemplo retires o campo status e que usava o enum Estadosworkflow"
         (let [s (schema->datomic-core '[^{:datomic/index true
                                           :datomic/tag   true}
                                         default
                                         ^{:datomic/tag-recursive  true
                                           :spec/tag-recursive     true
                                           :graphviz/tag-recursive true}

                                         Workflow
                                         [^{:type                                 String, :cardinality 1, :optional false
                                            :model.attr/persiste-estado-workflow? true
                                            :doc                                  "Estado da máquina de estados associada à entidade"} status
                                          ^{:type String, :cardinality 1, :optional false,
                                            :doc  "Identificador do workflow - namespace completo"} ident
                                          ^EmploymentType employment-type]


                                         ^{:enum               true
                                           :model.attr/dominio :enum/teste}

                                         EmploymentType
                                         [FULL_TIME
                                          ^{:doc "Documented enum"}
                                          PART_TIME]

                                         ^{:enum               true
                                           :model.attr/dominio :enum/estado-do-workflow}
                                         Estadosworkflow
                                         [ACEITO]])]
           (fact "Não é gerado o enum do atributo "
                 (set/difference #{:employment-type/full-time :employment-type/part-time :estados-workflow/aceito}
                                 (set (select [ALL :db/ident] s)))
                 => #{:estados-workflow/aceito})))

  (facts "Não são gerados campos para interfaces mas o enum referenciado pelo campo da interface é gerado..."
         (let [s (schema->datomic-core '[^{:datomic/index true
                                           :datomic/tag   true}
                                         default
                                         ^{:datomic/tag-recursive  true
                                           :spec/tag-recursive     true
                                           :graphviz/tag-recursive true}

                                         ^{:interface true}
                                         Workflow
                                         [^{:type                                 Estados-workflow, :cardinality 1, :optional false
                                            :model.attr/persiste-estado-workflow? true
                                            :doc                                  "Estado da máquina de estados associada à entidade"} status
                                          ^{:type String, :cardinality 1, :optional false,
                                            :doc  "Identificador do workflow - namespace completo"} ident
                                          ^EmploymentType employment-type]

                                         ^{:enum               true
                                           :model.attr/dominio :enum/teste}

                                         EmploymentType
                                         [FULL_TIME
                                          ^{:doc "Documented enum"}
                                          PART_TIME]

                                         ^{:enum               true
                                           :model.attr/dominio :enum/estado-do-workflow}
                                         Estados-workflow
                                         [ACEITO]])]
           (fact "o datomic/tag default é aplicado.."
                 (set (select [ALL :db/ident] s))
                 => #{:employment-type/full-time
                      :employment-type/part-time
                      :estados-workflow/aceito}))))

(deftest test-expansion-ocotopus

  (facts "Diferencas entre ocotopus e core"
         (let [s (schema->datomic '[^{:datomic/tag                true

                                      :model.attr/apenas-runtime? false}

                                    default

                                    ^{:interface true}

                                    Person
                                    [^{:type                       String
                                       :model.attr/apenas-runtime? false}
                                     name
                                     ^{:type           ID
                                       :datomic/unique :db.unique/value
                                       :optional       false}
                                     id]

                                    Employee
                                    [^ID id
                                     ^String name
                                     ^{:datomic/type                       :db.type/tuple
                                       :datomic/tupleType                  :db/long
                                       :model.attr/persisted?              true
                                       :model.attr/restricoes-persistencia "[[?eid :model/attr]]"}
                                     tupla
                                     ^{:type             String
                                       :doc              "The very employee number of this employee"
                                       :datomic/unique   :db.unique/identity
                                       :optional         true
                                       :datomic/fulltext true}
                                     number
                                     ^Float salary
                                     ^Integer age
                                     ^DateTime start-date
                                     ^Employee supervisor
                                     ^{:type        Employee
                                       :cardinality [0 n]
                                       :doc         "Has documentation"
                                       :deprecation "But also deprecation"}
                                     co-workers
                                     ^{:type                       Keyword
                                       :model.attr/apenas-runtime? true}
                                     keyword-type
                                     ^{:type                       Symbol}
                                     symbol-type
                                     ^{:type Uri}
                                     uri-type
                                     ^{:datomic/type :db.type/double}
                                     double-type
                                     ^{:datomic/type :db.type/bigdec
                                       :deprecation  "This is deprecated"}
                                     bigdec-type
                                     ^{:type UUID}
                                     uuid
                                     ^{:datomic/type       :db.type/tuple
                                       :datomic/tupleAttrs [:employee/age :employee/co-workers]
                                       :cardinality        1
                                       :doc                "Identificador entidade composta"
                                       :spec/tag           false}
                                     composite-key
                                     ^EmploymentType employment-type
                                     ^Estadoworkflow status
                                     ^SearchResult last-search-results]

                                    ^{:union true}
                                    SearchResult
                                    [Employee Person EmploymentType]

                                    ^{:enum               true
                                      :model.attr/dominio :enum/teste}
                                    EmploymentType
                                    [FULL_TIME
                                     ^{:doc "Documented enum"}
                                     PART_TIME]
                                    ^{:enum               true
                                      :model.attr/dominio :enum/estado-do-workflow}
                                    Estadoworkflow
                                    [ACEITO]])]

           (fact "Todos ID ou Tuplas- composite tem :db/unique, default :db.unique/entity, sem precisar declarar. nao gera mais unique para
           tipos datomic uuid declarados como type."
                 (select [ALL ALL (collect-one :db/ident) (must :db/unique)] s)
                 => (match (mt/in-any-order [[:employee/id :db.unique/identity] [:employee/number :db.unique/identity]
                                             [:person/id :db.unique/value] [:employee/composite-key :db.unique/identity]])))

           (fact "Todos String tem full-text, default true, sem precisar declarar"
                 (select [ALL ALL (collect-one :db/ident) (must :db/fulltext)] s)
                 => (match (mt/in-any-order [[:employee/name false] [:employee/number true] [:person/name false]])))

           (facts "Só os atributos marcados explicitamente como :model.attr/apenas-runtime? true não tem default false.
        Gerado tb os campos de Interface, (Person) e composite-keys."
                  (fact
                    (set (select [ALL FIRST]
                                 (select [ALL ALL (collect-one :db/ident) (pred #(= (:formiguinhas/apenas-runtime? %) false))] s)))
                    => #{:person/name
                         :person/id
                         :employee/age
                         :employee/bigdec-type
                         :employee/co-workers
                         :employee/double-type
                         :employee/employment-type
                         :employee/id
                         :employee/status
                         :employee/last-search-results
                         :employee/name
                         :employee/number
                         :employee/salary
                         :employee/start-date
                         :employee/symbol-type
                         :employee/supervisor
                         :employee/tupla
                         :employee/uri-type
                         :employee/uuid
                         :employee/composite-key})


                  (fact "os campos composite-keys são gerados na ultima posicao do vetor de transacoes"
                        (select [LAST ALL :db/ident] s)
                        => [:employee/composite-key])

                  (fact "consegue com type Keywotd"

                        (select-one [ALL ALL (pred #(= (:db/ident %) :employee/keyword-type))] s)
                        => (match {:db/valueType :db.type/keyword}))

                  (fact "consegue com type Symbol"

                        (select-one [ALL ALL (pred #(= (:db/ident %) :employee/symbol-type))] s)
                        => (match {:db/valueType :db.type/symbol}))

                  (fact "consegue com type Uri"

                        (select-one [ALL ALL (pred #(= (:db/ident %) :employee/uri-type))] s)
                        => (match {:db/valueType :db.type/uri}))

                  (fact "consegue com type UUID"

                        (select-one [ALL ALL (pred #(= (:db/ident %) :employee/uuid))] s)
                        => (match {:db/valueType :db.type/uuid}))

                  (fact "consegue gerar corretamenet qtipo :db/keyword"
                        (select [ALL FIRST]
                                (select [ALL ALL (collect-one :db/ident) (pred #(= (:formiguinhas/apenas-runtime? %) true))] s))
                        => [:employee/keyword-type])

                  (fact "1. gera corretamente os enums, na posicao correta, juntos com os atributos comuns, e com as referencias do dominio "
                        (select [ALL FIRST]
                                (select [(nthpath 1) ALL (collect-one :db/ident) (must :formiguinhas/dominio)] s))
                        => [:employment-type/full-time :employment-type/part-time :estadoworkflow/aceito])

                  (fact "2. gera corretamente os enums, na posicao correta, juntos com os atributos comuns, e com as referencias do dominio "
                        (select [ALL FIRST]
                                (select [(nthpath 1) ALL (collect-one :db/ident) (pred #(= (:formiguinhas/dominio %) [:enum/teste]))] s))
                        => [:employment-type/full-time :employment-type/part-time])

                  (fact "1. gera corretamente os metadados que podem referenciar enums"
                        (select [ALL FIRST]
                                (select [ALL ALL (collect-one :db/ident) (pred #(= (:formiguinhas/dominios-que-pode-referenciar %) :enum/teste))] s))
                        => [:employee/employment-type])

                  (fact "2. gera corretamente os metadados que podem referenciar enums"
                        (select [ALL FIRST]
                                (select [ALL ALL (collect-one :db/ident) (must :formiguinhas/dominios-que-pode-referenciar)] s))
                        => [:employee/employment-type :employee/status])

                  (fact "Gera corretamente ps dominios de enums na primeira posicao do vetor de transacoes"
                        (set (select [FIRST ALL :db/ident] s))
                        => #{:enum/teste :enum/estado-do-workflow})

                  (fact "1.Gera corretamente atributos com propreidade de restricao de persistencia "
                        (select-one [(nthpath 1) ALL (collect-one :db/ident) (must :formiguinhas/restricoes-persistencia)] s)
                        => [:employee/tupla "[[?eid :model/attr]]"])

                  (fact "1. gera corretamente os metadados de opcionalidade"
                        (select [ALL FIRST]
                                (select [ALL ALL (collect-one :db/ident) (pred :formiguinhas/opcional?)] s))
                        => [:employee/number])))))

(deftest test-expansion-ocotopus-2

  (facts "Diferencas entre ocotopus e core"
         (let [s (schema->datomic '[^{:datomic/index true
                                      :datomic/tag   true}
                                    default
                                    ^{:datomic/tag-recursive  true
                                      :spec/tag-recursive     true
                                      :graphviz/tag-recursive true}

                                    ^{:interface true}
                                    Workflow
                                    [^{:type                                 Estados-Workflow, :cardinality 1, :optional false
                                       :model.attr/persiste-estado-workflow? true
                                       :doc                                  "Estado da máquina de estados associada à entidade"} status
                                     ^{:type String, :cardinality 1, :optional false,
                                       :doc  "Identificador do workflow - namespace completo"} ident]

                                    Person
                                    [^{:type                       String
                                       :model.attr/apenas-runtime? false}
                                     name
                                     ^Estado-Workflow-Person status]



                                    Employee
                                    [
                                     ^String name
                                     ^{:datomic/type          :db.type/tuple
                                       :datomic/tupleType     :db/long
                                       :model.attr/persisted? true} tupla
                                     ^{:type             String
                                       :doc              "The very employee number of this employee"
                                       :datomic/unique   :db.unique/identity
                                       :datomic/fulltext true}
                                     number
                                     ^{:datomic/type          :db.type/tuple
                                       :datomic/tupleType     :db/long
                                       :model.attr/persisted? true} tupla
                                     ^{:datomic/type                             :db.type/ref
                                       :model.attr/dominios-que-pode-referenciar [:enum.dominio/atributos-do-schema]}
                                     atributo-que-pode-referenciar-outro-atributo
                                     ^EmploymentType employment-type
                                     ^Estado-Workflow-Employee status
                                     ^SearchResult last-search-results]


                                    ^{:union true}
                                    SearchResult
                                    [Employee Person EmploymentType]

                                    ^{:enum               true
                                      :model.attr/dominio :enum/employment-type}
                                    EmploymentType
                                    [FULL_TIME
                                     ^{:doc "Documented enum"}
                                     PART_TIME]

                                    ^{:enum               true
                                      :model.attr/dominio :enum/estado-workflow.person}
                                    Estado-Workflow-Person
                                    [ACEITO]

                                    ^{:enum               true
                                      :model.attr/dominio :enum/estado-workflow.employee}
                                    Estado-Workflow-Employee
                                    [ACEITO]

                                    ^{:enum               true
                                      :union              true
                                      :model.attr/dominio :enum/estados-workflow}
                                    Estados-Workflow
                                    [Estado-Workflow.Employee Estado-Workflow.Person]])]



           (facts "Geração de enums hierarquicos."


                  (fact "0. gera corretamente os enums, na posicao correta, juntos com os atributos comuns, e com as referencias do dominio "
                        (set (select [ALL FIRST]
                                     (select [(nthpath 1) ALL (collect-one :db/ident) (must :formiguinhas/dominio)] s)))
                        => #{:employment-type/full-time
                             :employment-type/part-time
                             :estado-workflow-employee/aceito
                             :estado-workflow-person/aceito})

                  (fact "1. gera corretamente os enums, na posicao correta, juntos com os atributos comuns, e com as referencias do dominio "
                        (set (select [ALL FIRST]
                                     (select [(nthpath 1) ALL (collect-one :db/ident) (pred #(= (:formiguinhas/dominio %) :enum/estados-workflow))] s)))
                        => #{} #_#{:estado-workflow-employee/aceito
                                   :estado-workflow-person/aceito})

                  (fact "2. gera corretamente os enums, na posicao correta, juntos com os atributos comuns, e com as referencias do dominio "
                        (select [ALL FIRST]
                                (select [(nthpath 1) ALL (collect-one :db/ident) (pred #(= (:formiguinhas/dominio %) [:enum/employment-type]))] s))
                        => [:employment-type/full-time :employment-type/part-time])

                  (fact "3. gera corretamente os enums, na posicao correta, juntos com os atributos comuns, e com as referencias do dominio "
                        (select [ALL FIRST]
                                (select [(nthpath 1) ALL (collect-one :db/ident) (pred #(= (:formiguinhas/dominio %) [:enum/estado-workflow.employee]))] s))
                        => [:estado-workflow-employee/aceito])

                  (fact "4. gera corretamente os enums, na posicao correta, juntos com os atributos comuns, e com as referencias do dominio "
                        (select [ALL FIRST]
                                (select [(nthpath 1) ALL (collect-one :db/ident) (pred #(= (:formiguinhas/dominio %) [:enum/estado-workflow.person]))] s))
                        => [:estado-workflow-person/aceito])


                  (fact "2. gera corretamente os metadados que podem referenciar enums"
                        (set (select [ALL FIRST]
                                     (select [ALL ALL (collect-one :db/ident) (must :formiguinhas/dominios-que-pode-referenciar)] s)))
                        => #{:employee/employment-type :employee/status :person/status :workflow/status
                             :employee/atributo-que-pode-referenciar-outro-atributo})

                  (fact "1. gera corretamente os metadados que podem referenciar enums"
                        (select [ALL FIRST]
                                (select [ALL ALL (collect-one :db/ident) (pred #(= (:formiguinhas/dominios-que-pode-referenciar %) :enum/estados-workflow))] s))
                        => [:workflow/status])

                  (fact "Gera corretamente ps dominios de enums na primeira posicao do vetor de transacoes"
                        (set (select [FIRST ALL :db/ident] s))
                        => #{:enum/employment-type :enum/estado-workflow.employee :enum/estado-workflow.person :enum/estados-workflow})))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; REF-114: contrato dos enums canonicos (importado da REF-113)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftest ref-114-enums-canonicos

  (facts "enum-com-dominio: enum Hodur com :model.attr/dominio gera dominio e valores com :formiguinhas/dominio"
         (let [s (schema->datomic '[^{:datomic/tag true} default
                                    Pedido [^StatusPedido status]
                                    ^{:enum               true
                                      :model.attr/dominio :enum.foo/status}
                                    StatusPedido [ABERTO FECHADO]])]
           (fact "o dominio do enum aparece na primeira posicao do vetor de transacoes"
                 (set (select [FIRST ALL :db/ident] s)) => #{:enum.foo/status})
           (fact "os valores do enum carregam :formiguinhas/dominio"
                 (set (select [ALL FIRST]
                              (select [(nthpath 1) ALL (collect-one :db/ident) (must :formiguinhas/dominio)] s)))
                 => #{:status-pedido/aberto :status-pedido/fechado})))

  (facts "enum-sem-dominio: enum Hodur consumido sem :model.attr/dominio falha com ex-info localizavel"
         (let [modelo '[^{:datomic/tag true} default
                        Pedido [^StatusPedido status]
                        ^{:enum true}
                        StatusPedido [ABERTO FECHADO]]]
           (fact "lanca ExceptionInfo"
                 (schema->datomic modelo) => (throws clojure.lang.ExceptionInfo))
           (fact "o ex-data identifica o enum problematico"
                 (capturar-ex-data #(schema->datomic modelo))
                 => (match {:erro :enum-sem-dominio
                            :enum "StatusPedido"}))))

  (facts "atributo-infere-dominio: atributo cujo :type aponta enum recebe dominio inferido"
         (let [s (schema->datomic '[^{:datomic/tag true} default
                                    Pedido [^StatusPedido status]
                                    ^{:enum               true
                                      :model.attr/dominio :enum.foo/status}
                                    StatusPedido [ABERTO FECHADO]])]
           (fact "o atributo recebe :formiguinhas/dominios-que-pode-referenciar inferido pelo :type"
                 (select-one [(nthpath 1) ALL (pred #(= (:db/ident %) :pedido/status))] s)
                 => (match {:formiguinhas/dominios-que-pode-referenciar :enum.foo/status}))))

  (facts "atributo-dominio-explicito-compativel: dominio explicito compativel e preservado"
         (let [s (schema->datomic '[^{:datomic/tag true} default
                                    Pedido [^{:type                                     StatusPedido
                                              :model.attr/dominios-que-pode-referenciar [:enum.foo/status]} status]
                                    ^{:enum               true
                                      :model.attr/dominio :enum.foo/status}
                                    StatusPedido [ABERTO FECHADO]])]
           (fact "o valor explicito (lista) e preservado"
                 (select-one [(nthpath 1) ALL (pred #(= (:db/ident %) :pedido/status))] s)
                 => (match {:formiguinhas/dominios-que-pode-referenciar [:enum.foo/status]}))))

  (facts "atributo-dominio-explicito-incompativel: dominio explicito divergente do inferido falha com ex-info"
         (let [modelo '[^{:datomic/tag true} default
                        Pedido [^{:type                                     StatusPedido
                                  :model.attr/dominios-que-pode-referenciar [:enum.bar/outro]} status]
                        ^{:enum               true
                          :model.attr/dominio :enum.foo/status}
                        StatusPedido [ABERTO FECHADO]]]
           (fact "lanca ExceptionInfo"
                 (schema->datomic modelo) => (throws clojure.lang.ExceptionInfo))
           (fact "o ex-data expoe dominio inferido e dominios explicitos"
                 (capturar-ex-data #(schema->datomic modelo))
                 => (match {:erro                :dominio-incompativel
                            :dominio-inferido    :enum.foo/status
                            :dominios-explicitos [:enum.bar/outro]}))))

  (facts "coexistencia-edn: enum Hodur novo coexiste com dominio externo (EDN) referenciado explicitamente"
         (let [s (schema->datomic '[^{:datomic/tag true} default
                                    Pedido [^StatusPedido status
                                            ^{:datomic/type                             :db.type/ref
                                              :model.attr/dominios-que-pode-referenciar [:enum.edn/externo]}
                                            externo]
                                    ^{:enum               true
                                      :model.attr/dominio :enum.foo/status}
                                    StatusPedido [ABERTO FECHADO]])]
           (fact "o schema Hodur gera apenas o dominio do enum Hodur (nao adota o dominio externo/EDN)"
                 (set (select [FIRST ALL :db/ident] s)) => #{:enum.foo/status})
           (fact "o atributo que referencia o dominio externo preserva a lista explicita"
                 (select-one [(nthpath 1) ALL (pred #(= (:db/ident %) :pedido/externo))] s)
                 => (match {:formiguinhas/dominios-que-pode-referenciar [:enum.edn/externo]}))))

  (facts "enum-orfao: enum declarado mas sem atributo consumidor nao gera tx-data por padrao"
         (let [s (schema->datomic '[^{:datomic/tag true} default
                                    Pedido [^String nome]
                                    ^{:enum               true
                                      :model.attr/dominio :enum.orfao/x}
                                    EnumOrfao [A B]])]
           (fact "nem o dominio nem os valores do enum orfao aparecem na tx-data"
                 (set (select [ALL ALL :db/ident] s)) => #{:pedido/nome}))))





