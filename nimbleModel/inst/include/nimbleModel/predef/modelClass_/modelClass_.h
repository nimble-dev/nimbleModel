// to be included from the predefined modelBase_nClass.
// Add "#include <nCompiler/predef/modelClass_/modelClass_.h>" to that file,
// after the declaration of modelBase_nClass.


template<class Derived>
class modelClass_ : public modelBase_nClass {
public:
    modelClass_() {};
    std::vector< std::shared_ptr<declFunBase_nClass> > declFunPtrs;
    std::map<std::string, size_t> name2index_map;
    double calculate_impl(std::shared_ptr<instrList_nClass> instrList) override {
        // double logProb(0.0);
        // const auto& instrVec = instrList->instr_nList->contents();
        // for (const auto& instr : instrVec) {
        //     logProb += declFunPtrs[instr->declID - 1 ]->calculate_cpp(instr);
        // }
        // return(logProb);
        return calc_op_impl< &declFunBase_nClass::calculate_cpp >(instrList);
    }
    double calculateDiff_impl(std::shared_ptr<instrList_nClass> instrList) override {
        return calc_op_impl< &declFunBase_nClass::calculateDiff_cpp >(instrList);
    }
    double getLogProb_impl(std::shared_ptr<instrList_nClass> instrList) override {
        return calc_op_impl< &declFunBase_nClass::getLogProb_cpp >(instrList);
    }

    template <auto Method>
    double calc_op_impl(std::shared_ptr<instrList_nClass> instrList) {
        double logProb(0.0);
        const auto& instrVec = instrList->instr_nList->contents();
        for (const auto& instr : instrVec) {
            logProb += ((*(declFunPtrs[instr->declID - 1 ])).*Method)(instr);
        }
        return(logProb);
    }

    // `node` is a single instr_nClass (not a list): identifies one declaration
    // (via declID) and (per declFunClass_::first_idx_) one node within it.
    int getParamID_impl(std::shared_ptr<instr_nClass> node, std::string param) override {
        return declFunPtrs[node->declID - 1]->getParamID_cpp(param);
    }
    
    std::unique_ptr<ETaccessorBase> getParam_impl(std::shared_ptr<instr_nClass> node, int paramID) override {
        return declFunPtrs[node->declID - 1]->getParam_cpp(node, paramID); //->get();
    }

    double getBound_impl(std::shared_ptr<instr_nClass> node, int boundID) override {
        return declFunPtrs[node->declID - 1]->getBound_cpp(node, boundID);
    }

    void simulate_impl(std::shared_ptr<instrList_nClass> instrList) {
        const auto& instrVec = instrList->instr_nList->contents();
        for (const auto& instr : instrVec) {
            declFunPtrs[instr->declID - 1 ]->simulate_cpp(instr);
        }
    }

    // One node (list step) of an instruction list, with no loop. `step` (1-based) numbers the
    // nodes of the whole list in calculation order. Instruction j holds list steps
    // offsets[j] + 1 through offsets[j] + nNodes, so a binary search finds the last j with
    // offsets[j] < step (skipping any instructions with no nodes). Returns that instruction
    // and sets `k` to the step within it (1-based).
    std::shared_ptr<instr_nClass> find_instr_for_step_(const instrList_nClass& instrList, int step, int& k) {
        if(step < 1 || step > instrList.nNodes_total)
            Rcpp::stop("step %d is outside the instruction list's %d steps", step, instrList.nNodes_total);
        const auto& offsets = instrList.offsets;
        int lo = 0, hi = offsets.size() - 1;
        while(lo < hi) {
            int mid = (lo + hi + 1) / 2;
            if(offsets[mid] < step) lo = mid; else hi = mid - 1;
        }
        k = step - offsets[lo];
        return instrList.instr_nList->contents()[lo];
    }
    template <auto Method>
    double calc_indexed_op_impl(std::shared_ptr<instrList_nClass> instrList, int step) {
        int k;
        auto instr = find_instr_for_step_(*instrList, step, k);
        return ((*(declFunPtrs[instr->declID - 1])).*Method)(instr, k);
    }
    double calculate_indexed_impl(std::shared_ptr<instrList_nClass> instrList, int step) override {
        return calc_indexed_op_impl< &declFunBase_nClass::calculate_singleton_cpp >(instrList, step);
    }
    double calculateDiff_indexed_impl(std::shared_ptr<instrList_nClass> instrList, int step) override {
        return calc_indexed_op_impl< &declFunBase_nClass::calculateDiff_singleton_cpp >(instrList, step);
    }
    double getLogProb_indexed_impl(std::shared_ptr<instrList_nClass> instrList, int step) override {
        return calc_indexed_op_impl< &declFunBase_nClass::getLogProb_singleton_cpp >(instrList, step);
    }
    void simulate_indexed_impl(std::shared_ptr<instrList_nClass> instrList, int step) override {
        int k;
        auto instr = find_instr_for_step_(*instrList, step, k);
        declFunPtrs[instr->declID - 1]->simulate_singleton_cpp(instr, k);
    }
    std::unique_ptr<ETaccessorBase> getParam_indexed_impl(std::shared_ptr<instrList_nClass> instrList, int step, int paramID) override {
        int k;
        auto instr = find_instr_for_step_(*instrList, step, k);
        return declFunPtrs[instr->declID - 1]->getParam_singleton_cpp(instr, k, paramID);
    }
    double getBound_indexed_impl(std::shared_ptr<instrList_nClass> instrList, int step, int boundID) override {
        int k;
        auto instr = find_instr_for_step_(*instrList, step, k);
        return declFunPtrs[instr->declID - 1]->getBound_singleton_cpp(instr, k, boundID);
    }
    Eigen::Tensor<double, 1> getValues_indexed_impl(std::shared_ptr<instrList_nClass> instrList, int step) override {
        int k;
        auto instr = find_instr_for_step_(*instrList, step, k);
        return declFunPtrs[instr->declID - 1]->getValues_singleton_cpp(instr, k);
    }
    void setValues_indexed_impl(std::shared_ptr<instrList_nClass> instrList, int step, Eigen::Tensor<double, 1> value) override {
        int k;
        auto instr = find_instr_for_step_(*instrList, step, k);
        declFunPtrs[instr->declID - 1]->setValues_singleton_cpp(instr, k, value);
    }
    // All the nodes of an instruction list, for values(model, nodes, mode = "node").
    // The total length is found first (cheaply: no values are copied), so the result is
    // allocated once and a wrong-length value is an error before anything is set.
    // There is one virtual call per instruction (not per node) for each pass.
    int valuesLength_impl_(const instrList_nClass &instrList) {
        int total = 0;
        for (const auto& instr : instrList.instr_nList->contents())
            total += declFunPtrs[instr->declID - 1]->valuesLength_cpp(instr);
        return total;
    }
    Eigen::Tensor<double, 1> getValues_nodes_impl(std::shared_ptr<instrList_nClass> instrList) override {
        Eigen::Tensor<double, 1> out(valuesLength_impl_(*instrList));
        int offset = 0;
        for (const auto& instr : instrList->instr_nList->contents())
            offset = declFunPtrs[instr->declID - 1]->getValues_into_cpp(instr, out, offset);
        return out;
    }
    void setValues_nodes_impl(std::shared_ptr<instrList_nClass> instrList, Eigen::Tensor<double, 1> value) override {
        const int total = valuesLength_impl_(*instrList);
        if (value.size() != total)
            Rcpp::stop("setValues: value has length %d but the nodes have %d values.", (int)value.size(), total);
        int offset = 0;
        for (const auto& instr : instrList->instr_nList->contents())
            offset = declFunPtrs[instr->declID - 1]->setValues_from_cpp(instr, value, offset);
    }

    // This version takes a character vector of names from R so that
    // the ordering of nodeFxns matches that in R, which is important for
    // the calculation instructions.
    // This may become rarely used because we will generate into a derived
    // model class a canonical ordering
    void do_setup_decl_mgmt_from_names(Rcpp::CharacterVector names)   {
        // Rprintf("Attempting setup_decl_mgmt_from_names with %d names\n", (int)names.length());
        Derived *self = static_cast<Derived*>(this);
        const auto& name2access = self->get_name2access();
        declFunPtrs.clear();
        name2index_map.clear();
        size_t n = names.length();
        for(size_t i = 0; i < n; ++i) {
            std::string name = Rcpp::as<std::string>(names[i]);
            auto it = name2access.find(name);
            if(it != name2access.end()) {
                std::shared_ptr<genericInterfaceBaseC> ptr = it->second->getInterfacePtr(dynamic_cast<genericInterfaceBaseC*>(self));
                // When looking up this way, we do expect always to find objects (ptr valid) and that they are nodeFxn ptrs (ptr2 valid).
                // So we can turn these messages into errors once things are working.
                bool got_one = (ptr != nullptr);
                if(got_one) {
                   // Rprintf("HOORAY: field %s is genericInterfaceBaseC\n", name.c_str());
                    std::shared_ptr<declFunBase_nClass> ptr2 = std::dynamic_pointer_cast<declFunBase_nClass>(ptr);
                    bool step_two = (ptr2 != nullptr);
                    if(step_two) {
                        // Rprintf("AND IT IS A NODEFXN PTR!\n");
                        name2index_map.emplace(name, declFunPtrs.size());
                        declFunPtrs.push_back(ptr2);
                    } else {
                        // Rprintf("but it is not a nodefxn ptr\n");
                    }
                } else {
                    // Rprintf("field %s is NOT a genericInterfaceBaseC\n", name.c_str());
                }
            }
        }
    }

    // This version scans all members to find nodeFxns.
    // The resulting ordering comes from the order of the name2access map,
    // and so may not match R. This was written first but may fall out of common use.
    // This may become rarely used because we will generate into a derived
    // model class a canonical ordering
    void setup_auto_decl_mgmt() {
        Derived *self = static_cast<Derived*>(this);
        const auto& name2access = self->get_name2access();
        size_t n = name2access.size();
        //Rprintf("There are %d member variables indexed:\n", (int)n);
        auto i_n2a = name2access.begin();
        auto end_n2a = name2access.end();
        declFunPtrs.clear();
        name2index_map.clear();
        size_t index = 0;
        for(; i_n2a != end_n2a; ++i_n2a) {
            std::shared_ptr<genericInterfaceBaseC> ptr = i_n2a->second->getInterfacePtr(dynamic_cast<genericInterfaceBaseC*>(self));
            bool got_one = (ptr != nullptr);
            if(got_one) {
               // Rprintf("HOORAY: field %s is genericInterfaceBaseC\n", i_n2a->first.c_str());
                std::shared_ptr<declFunBase_nClass> ptr2 = std::dynamic_pointer_cast<declFunBase_nClass>(ptr);
                bool step_two = (ptr2 != nullptr);
                if(step_two) {
                //    Rprintf("AND IT IS A NODEFXN PTR!\n");
                    declFunPtrs.push_back(ptr2);
                    name2index_map.emplace(i_n2a->first, index++);
                } else {
                  //  Rprintf("but it is not a nodefxn ptr\n");
                }
            }
            else {
              //  Rprintf("field %s is NOT a genericInterfaceBaseC\n", i_n2a->first.c_str());
            }
        }
    }
    void c_print_nodes() {
        auto i_n2i = name2index_map.begin();
        auto end_n2i = name2index_map.end();
        Rprintf("0-based index: name\n");
        for(; i_n2i != end_n2i; ++i_n2i) {
            Rprintf("%d: %s\n", i_n2i->first.c_str(), (int)i_n2i->second);
        }
    }
    void set_from_list(Rcpp::List Rlist) {
        Rcpp::CharacterVector Rnames = Rlist.names();
        size_t len = Rnames.length();
        for(size_t i = 0; i < len; ++i) {
            // explicit cast is needed because even though Rnames[i] can cast to a string,
            // set_value takes a const string& so we need an object in place here.
            // set_value fails safely if a name is not found.
            static_cast<Derived*>(this)->set_value(std::string(Rnames[i]), Rlist[i]);
        }
    }
    void resize_from_list(Rcpp::List Rlist) {
        Rcpp::CharacterVector Rnames = Rlist.names();
        size_t len = Rnames.length();
        size_t vec_len;
        Rcpp::IntegerVector vs;
        for(size_t i = 0; i < len; ++i) {
            // explicit cast is needed because even though Rnames[i] can cast to a string,
            // set_value takes a const string& so we need an object in place here.
            vs = Rlist[i];
            vec_len = vs.length();
            std::unique_ptr<ETaccessorBase> ETA = static_cast<Derived*>(this)->access(std::string(Rnames[i]));
            // if the name was not found, a "Problem:" message was emitted, and we skip using it here.
            // Every variable is set to NA (as in R), since Eigen's resize() leaves
            // values uninitialized. A scalar (no sizes) is not resized, only set to NA.
            if(ETA) {
                switch(vec_len) {
                    case 0 :
                    ETA->template scalar<double>() = NA_REAL;
                    break;
                    case 1 :
                    ETA->template ref<1>().resize(vs[0]);
                    ETA->template ref<1>().setConstant(NA_REAL);
                    break;
                    case 2 :
                    ETA->template ref<2>().resize(vs[0], vs[1]);
                    ETA->template ref<2>().setConstant(NA_REAL);
                    break;
                    case 3 :
                    ETA->template ref<3>().resize(vs[0], vs[1], vs[2]);
                    ETA->template ref<3>().setConstant(NA_REAL);
                    break;
                    case 4 :
                    ETA->template ref<4>().resize(vs[0], vs[1], vs[2], vs[3]);
                    ETA->template ref<4>().setConstant(NA_REAL);
                    break;
                    case 5 :
                    ETA->template ref<5>().resize(vs[0], vs[1], vs[2], vs[3], vs[4]);
                    ETA->template ref<5>().setConstant(NA_REAL);
                    break;
                    case 6 :
                    ETA->template ref<6>().resize(vs[0], vs[1], vs[2], vs[3], vs[4], vs[5]);
                    ETA->template ref<6>().setConstant(NA_REAL);
                    break;
                }
            }
        }
    }
};

// Support for nimble2's values(model, nodes[i], mode = "node") <- y, which becomes
// setValues_indexed_(model, instrList, i) = y. When generating code,
// we know we are on the LHS, and it is easiest to modify the LHS alone.
// Using a proxy object with an operator=() makes that simple.
struct SetValuesIndexedProxy_ {
    std::shared_ptr<modelBase_nClass> model;
    std::shared_ptr<instrList_nClass> instrList;
    int step;
    void operator=(const Eigen::Tensor<double, 1> &v) {
        model->setValues_indexed_impl(instrList, step, v);
    }
    void operator=(double x) {
        Eigen::Tensor<double, 1> v(1);
        v(0) = x;
        model->setValues_indexed_impl(instrList, step, v);
    }
};

template<typename M>
SetValuesIndexedProxy_ setValues_indexed_(const std::shared_ptr<M> &model,
                                          std::shared_ptr<instrList_nClass> instrList, int step) {
    return SetValuesIndexedProxy_{model, instrList, step};
}

// The same for values(model, nodes, mode = "node") <- y, which becomes
// setValues_nodes_(model, instrList) = y.
struct SetValuesNodesProxy_ {
    std::shared_ptr<modelBase_nClass> model;
    std::shared_ptr<instrList_nClass> instrList;
    void operator=(const Eigen::Tensor<double, 1> &v) {
        model->setValues_nodes_impl(instrList, v);
    }
    void operator=(double x) {
        Eigen::Tensor<double, 1> v(1);
        v(0) = x;
        model->setValues_nodes_impl(instrList, v);
    }
};

template<typename M>
SetValuesNodesProxy_ setValues_nodes_(const std::shared_ptr<M> &model,
                                      std::shared_ptr<instrList_nClass> instrList) {
    return SetValuesNodesProxy_{model, instrList};
}
