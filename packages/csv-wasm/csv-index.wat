(module
  (type (;0;) (func (param i32) (result i32)))
  (type (;1;) (func (param i32 i32)))
  (type (;2;) (func (param i32 i32 i32 i32 i32) (result i32)))
  (type (;3;) (func (result i32)))
  (func (;0;) (type 0) (param i32) (result i32)
    block  ;; label = @1
      local.get 0
      i32.const 16385
      i32.lt_u
      br_if 0 (;@1;)
      unreachable
    end
    i32.const 65536)
  (func (;1;) (type 1) (param i32 i32)
    block  ;; label = @1
      block  ;; label = @2
        local.get 0
        i32.const 65536
        i32.ne
        br_if 0 (;@2;)
        local.get 1
        i32.const 16385
        i32.lt_u
        br_if 1 (;@1;)
      end
      unreachable
    end)
  (func (;2;) (type 2) (param i32 i32 i32 i32 i32) (result i32)
    (local i32 i32 i32 i32 i32 i32 i32 i32 i32 i32 i32 i32 i32 i32)
    block  ;; label = @1
      local.get 0
      i32.const 65536
      i32.ne
      br_if 0 (;@1;)
      local.get 1
      i32.const 16384
      i32.gt_u
      br_if 0 (;@1;)
      local.get 1
      i32.const 0
      i32.load offset=81920
      local.tee 5
      i32.const 2147483647
      i32.xor
      i32.gt_u
      br_if 0 (;@1;)
      block  ;; label = @2
        local.get 1
        i32.eqz
        br_if 0 (;@2;)
        local.get 3
        i32.const 1
        i32.xor
        local.set 6
        i32.const 0
        i32.load8_u offset=81924
        local.set 7
        i32.const 0
        i32.load8_u offset=81925
        local.set 8
        i32.const 0
        i32.load8_u offset=4278304
        local.set 9
        i32.const 0
        i32.load offset=4278308
        local.set 10
        i32.const 0
        i32.load offset=4278312
        local.set 11
        i32.const 0
        i32.load offset=4276244
        local.set 12
        i32.const 0
        i32.load offset=4276248
        local.set 13
        i32.const 0
        i32.load offset=4278316
        local.set 14
        i32.const 0
        local.set 0
        block  ;; label = @3
          loop  ;; label = @4
            local.get 0
            i32.load8_u offset=65536
            local.set 15
            block  ;; label = @5
              block  ;; label = @6
                block  ;; label = @7
                  block  ;; label = @8
                    block  ;; label = @9
                      block  ;; label = @10
                        block  ;; label = @11
                          block  ;; label = @12
                            block  ;; label = @13
                              block  ;; label = @14
                                block  ;; label = @15
                                  block  ;; label = @16
                                    local.get 7
                                    i32.const 1
                                    i32.and
                                    i32.eqz
                                    br_if 0 (;@16;)
                                    i32.const 0
                                    i32.const 0
                                    i32.store8 offset=81924
                                    local.get 15
                                    i32.const 34
                                    i32.ne
                                    br_if 1 (;@15;)
                                    i32.const 0
                                    i32.const 1
                                    i32.store8 offset=4278304
                                    i32.const 9
                                    local.set 16
                                    local.get 10
                                    i32.const 9
                                    i32.ne
                                    br_if 4 (;@12;)
                                    br 8 (;@8;)
                                  end
                                  block  ;; label = @16
                                    local.get 15
                                    i32.const 34
                                    i32.ne
                                    br_if 0 (;@16;)
                                    local.get 10
                                    local.set 16
                                    local.get 8
                                    local.set 17
                                    br 10 (;@6;)
                                  end
                                  local.get 8
                                  i32.const 1
                                  i32.and
                                  i32.eqz
                                  br_if 1 (;@14;)
                                  i32.const 1
                                  local.set 9
                                  i32.const 0
                                  local.set 7
                                  i32.const 0
                                  i32.const 1
                                  i32.store8 offset=4278304
                                  block  ;; label = @16
                                    local.get 10
                                    i32.const 9
                                    i32.ne
                                    br_if 0 (;@16;)
                                    i32.const 9
                                    local.set 10
                                    i32.const 1
                                    local.set 8
                                    br 11 (;@5;)
                                  end
                                  local.get 15
                                  i32.const -9
                                  i32.add
                                  local.tee 7
                                  i32.const 23
                                  i32.gt_u
                                  br_if 4 (;@11;)
                                  i32.const 1
                                  local.get 7
                                  i32.shl
                                  i32.const 8388627
                                  i32.and
                                  i32.eqz
                                  br_if 4 (;@11;)
                                  i32.const 1
                                  local.set 9
                                  i32.const 9
                                  local.set 16
                                  block  ;; label = @16
                                    local.get 10
                                    i32.const 8
                                    i32.le_u
                                    br_if 0 (;@16;)
                                    i32.const 1
                                    local.set 8
                                    br 4 (;@12;)
                                  end
                                  i32.const 1
                                  local.get 10
                                  i32.shl
                                  i32.const 404
                                  i32.and
                                  i32.eqz
                                  br_if 2 (;@13;)
                                  i32.const 8
                                  local.set 16
                                  br 5 (;@10;)
                                end
                                i32.const 0
                                i32.const 0
                                i32.store8 offset=81925
                              end
                              i32.const 2
                              local.set 7
                              br 6 (;@7;)
                            end
                            i32.const 1
                            local.set 17
                            i32.const 1
                            local.set 8
                            local.get 10
                            i32.eqz
                            br_if 3 (;@9;)
                          end
                          i32.const 4
                          local.set 7
                          br 4 (;@7;)
                        end
                        i32.const 0
                        local.set 7
                        br 3 (;@7;)
                      end
                      i32.const 1
                      local.set 7
                      br 2 (;@7;)
                    end
                    i32.const 3
                    local.set 7
                    br 1 (;@7;)
                  end
                  i32.const 5
                  local.set 7
                end
                loop  ;; label = @7
                  block  ;; label = @8
                    block  ;; label = @9
                      block  ;; label = @10
                        block  ;; label = @11
                          block  ;; label = @12
                            block  ;; label = @13
                              block  ;; label = @14
                                block  ;; label = @15
                                  block  ;; label = @16
                                    block  ;; label = @17
                                      block  ;; label = @18
                                        block  ;; label = @19
                                          block  ;; label = @20
                                            block  ;; label = @21
                                              block  ;; label = @22
                                                block  ;; label = @23
                                                  block  ;; label = @24
                                                    block  ;; label = @25
                                                      block  ;; label = @26
                                                        block  ;; label = @27
                                                          local.get 7
                                                          br_table 0 (;@27;) 1 (;@26;) 4 (;@23;) 11 (;@16;) 12 (;@15;) 14 (;@13;) 14 (;@13;)
                                                        end
                                                        local.get 15
                                                        i32.const -48
                                                        i32.add
                                                        i32.const 255
                                                        i32.and
                                                        i32.const 9
                                                        i32.gt_u
                                                        br_if 2 (;@24;)
                                                        i32.const 1
                                                        local.set 17
                                                        i32.const 2
                                                        local.set 16
                                                        local.get 10
                                                        i32.const 3
                                                        i32.lt_u
                                                        br_if 4 (;@22;)
                                                        i32.const 4
                                                        local.set 16
                                                        local.get 10
                                                        i32.const 5
                                                        i32.lt_u
                                                        br_if 4 (;@22;)
                                                        i32.const 7
                                                        local.set 16
                                                        i32.const 1
                                                        local.set 8
                                                        local.get 10
                                                        i32.const 7
                                                        i32.gt_u
                                                        br_if 1 (;@25;)
                                                        i32.const 1
                                                        local.set 7
                                                        br 19 (;@7;)
                                                      end
                                                      local.get 5
                                                      local.set 7
                                                      local.get 0
                                                      local.set 10
                                                      i32.const 1
                                                      local.set 17
                                                      br 4 (;@21;)
                                                    end
                                                    i32.const 9
                                                    local.set 16
                                                    br 16 (;@8;)
                                                  end
                                                  block  ;; label = @24
                                                    block  ;; label = @25
                                                      block  ;; label = @26
                                                        block  ;; label = @27
                                                          block  ;; label = @28
                                                            local.get 15
                                                            i32.const 255
                                                            i32.and
                                                            i32.const -43
                                                            i32.add
                                                            br_table 0 (;@28;) 2 (;@26;) 0 (;@28;) 1 (;@27;) 2 (;@26;)
                                                          end
                                                          i32.const 1
                                                          local.set 8
                                                          i32.const 1
                                                          local.set 16
                                                          local.get 10
                                                          br_table 19 (;@8;) 2 (;@25;) 2 (;@25;) 2 (;@25;) 2 (;@25;) 3 (;@24;) 2 (;@25;)
                                                        end
                                                        i32.const 1
                                                        local.set 17
                                                        i32.const 4
                                                        local.set 16
                                                        local.get 10
                                                        i32.const 2
                                                        i32.eq
                                                        br_if 4 (;@22;)
                                                        i32.const 3
                                                        i32.const 9
                                                        local.get 10
                                                        i32.const 2
                                                        i32.lt_u
                                                        select
                                                        local.set 16
                                                        i32.const 1
                                                        local.set 8
                                                        br 18 (;@8;)
                                                      end
                                                      i32.const 1
                                                      local.set 8
                                                      i32.const 9
                                                      local.set 16
                                                      local.get 15
                                                      i32.const 223
                                                      i32.and
                                                      i32.const 69
                                                      i32.ne
                                                      br_if 17 (;@8;)
                                                      i32.const 9
                                                      i32.const 5
                                                      local.get 10
                                                      i32.const -2
                                                      i32.add
                                                      i32.const -3
                                                      i32.and
                                                      select
                                                      local.set 16
                                                      br 17 (;@8;)
                                                    end
                                                    i32.const 9
                                                    local.set 16
                                                    br 16 (;@8;)
                                                  end
                                                  i32.const 6
                                                  local.set 16
                                                  br 15 (;@8;)
                                                end
                                                block  ;; label = @23
                                                  local.get 2
                                                  local.get 15
                                                  i32.const 255
                                                  i32.and
                                                  local.tee 18
                                                  i32.ne
                                                  br_if 0 (;@23;)
                                                  local.get 11
                                                  i32.const 1024
                                                  i32.ge_u
                                                  br_if 22 (;@1;)
                                                  block  ;; label = @24
                                                    local.get 6
                                                    local.get 12
                                                    i32.const 0
                                                    i32.ne
                                                    i32.or
                                                    i32.const 1
                                                    i32.ne
                                                    br_if 0 (;@24;)
                                                    local.get 10
                                                    i32.eqz
                                                    br_if 0 (;@24;)
                                                    local.get 11
                                                    i32.const 1
                                                    i32.store8 offset=4276256
                                                    block  ;; label = @25
                                                      local.get 10
                                                      i32.const 8
                                                      i32.gt_u
                                                      br_if 0 (;@25;)
                                                      i32.const 1
                                                      local.get 10
                                                      i32.shl
                                                      i32.const 404
                                                      i32.and
                                                      br_if 1 (;@24;)
                                                    end
                                                    local.get 11
                                                    i32.const 1
                                                    i32.store8 offset=4277280
                                                  end
                                                  i32.const 0
                                                  local.set 17
                                                  i32.const 0
                                                  local.get 11
                                                  i32.const 1
                                                  i32.add
                                                  local.tee 11
                                                  i32.store offset=4278312
                                                  i32.const 0
                                                  i32.const 0
                                                  i32.store offset=4278308
                                                  br 6 (;@17;)
                                                end
                                                i32.const 0
                                                local.set 8
                                                i32.const 0
                                                local.set 7
                                                block  ;; label = @23
                                                  block  ;; label = @24
                                                    local.get 18
                                                    i32.const -10
                                                    i32.add
                                                    br_table 0 (;@24;) 1 (;@23;) 1 (;@23;) 19 (;@5;) 1 (;@23;)
                                                  end
                                                  local.get 11
                                                  i32.const 0
                                                  i32.ne
                                                  local.get 9
                                                  i32.or
                                                  i32.const 1
                                                  i32.and
                                                  i32.eqz
                                                  br_if 13 (;@10;)
                                                  local.get 12
                                                  i32.const 1048576
                                                  i32.ge_u
                                                  br_if 22 (;@1;)
                                                  local.get 11
                                                  i32.const 1024
                                                  i32.ge_u
                                                  br_if 22 (;@1;)
                                                  block  ;; label = @24
                                                    local.get 12
                                                    i32.eqz
                                                    local.get 6
                                                    i32.const 1
                                                    i32.xor
                                                    i32.and
                                                    br_if 0 (;@24;)
                                                    local.get 10
                                                    i32.eqz
                                                    br_if 0 (;@24;)
                                                    local.get 11
                                                    i32.const 1
                                                    i32.store8 offset=4276256
                                                    block  ;; label = @25
                                                      local.get 10
                                                      i32.const 8
                                                      i32.gt_u
                                                      br_if 0 (;@25;)
                                                      i32.const 1
                                                      local.get 10
                                                      i32.shl
                                                      i32.const 404
                                                      i32.and
                                                      br_if 1 (;@24;)
                                                    end
                                                    local.get 11
                                                    i32.const 1
                                                    i32.store8 offset=4277280
                                                  end
                                                  i32.const 0
                                                  i32.const 0
                                                  i32.store offset=4278308
                                                  block  ;; label = @24
                                                    local.get 11
                                                    local.get 13
                                                    i32.lt_u
                                                    br_if 0 (;@24;)
                                                    i32.const 0
                                                    local.get 11
                                                    i32.const 1
                                                    i32.add
                                                    local.tee 13
                                                    i32.store offset=4276248
                                                  end
                                                  local.get 12
                                                  i32.const 2
                                                  i32.shl
                                                  local.get 14
                                                  i32.store offset=81936
                                                  i32.const 0
                                                  local.set 11
                                                  i32.const 0
                                                  local.get 12
                                                  i32.const 1
                                                  i32.add
                                                  local.tee 12
                                                  i32.store offset=4276244
                                                  i32.const 0
                                                  local.get 5
                                                  i32.const 1
                                                  i32.add
                                                  local.tee 14
                                                  i32.store offset=4278316
                                                  i32.const 0
                                                  i32.const 0
                                                  i32.store offset=4278312
                                                  i32.const 0
                                                  i32.const 0
                                                  i32.store8 offset=4278304
                                                  i32.const 0
                                                  local.set 9
                                                  i32.const 0
                                                  local.set 17
                                                  br 6 (;@17;)
                                                end
                                                i32.const 0
                                                local.set 8
                                                i32.const 0
                                                i32.const 1
                                                i32.store8 offset=4278304
                                                i32.const 9
                                                local.set 16
                                                local.get 10
                                                i32.const 9
                                                i32.eq
                                                br_if 8 (;@14;)
                                                block  ;; label = @23
                                                  local.get 18
                                                  i32.const -9
                                                  i32.add
                                                  local.tee 7
                                                  i32.const 23
                                                  i32.gt_u
                                                  br_if 0 (;@23;)
                                                  i32.const 1
                                                  local.get 7
                                                  i32.shl
                                                  i32.const 8388627
                                                  i32.and
                                                  i32.eqz
                                                  br_if 0 (;@23;)
                                                  i32.const 0
                                                  local.set 17
                                                  i32.const 9
                                                  local.set 16
                                                  block  ;; label = @24
                                                    local.get 10
                                                    i32.const 8
                                                    i32.le_u
                                                    br_if 0 (;@24;)
                                                    i32.const 0
                                                    local.set 8
                                                    br 16 (;@8;)
                                                  end
                                                  i32.const 1
                                                  local.get 10
                                                  i32.shl
                                                  i32.const 404
                                                  i32.and
                                                  i32.eqz
                                                  br_if 5 (;@18;)
                                                  i32.const 8
                                                  local.set 16
                                                  br 1 (;@22;)
                                                end
                                                block  ;; label = @23
                                                  local.get 15
                                                  i32.const -48
                                                  i32.add
                                                  i32.const 255
                                                  i32.and
                                                  i32.const 9
                                                  i32.gt_u
                                                  br_if 0 (;@23;)
                                                  i32.const 2
                                                  local.set 16
                                                  i32.const 0
                                                  local.set 17
                                                  local.get 10
                                                  i32.const 2
                                                  i32.le_u
                                                  br_if 1 (;@22;)
                                                  i32.const 4
                                                  local.set 16
                                                  local.get 10
                                                  i32.const 5
                                                  i32.lt_u
                                                  br_if 1 (;@22;)
                                                  i32.const 7
                                                  local.set 16
                                                  i32.const 0
                                                  local.set 8
                                                  block  ;; label = @24
                                                    local.get 10
                                                    i32.const 7
                                                    i32.gt_u
                                                    br_if 0 (;@24;)
                                                    local.get 5
                                                    local.set 7
                                                    local.get 0
                                                    local.set 10
                                                    i32.const 0
                                                    local.set 17
                                                    br 3 (;@21;)
                                                  end
                                                  i32.const 9
                                                  local.set 16
                                                  br 15 (;@8;)
                                                end
                                                block  ;; label = @23
                                                  block  ;; label = @24
                                                    local.get 18
                                                    i32.const -43
                                                    i32.add
                                                    br_table 0 (;@24;) 4 (;@20;) 0 (;@24;) 1 (;@23;) 4 (;@20;)
                                                  end
                                                  i32.const 6
                                                  i32.const 9
                                                  local.get 10
                                                  i32.const 5
                                                  i32.eq
                                                  select
                                                  i32.const 1
                                                  local.get 10
                                                  select
                                                  local.set 16
                                                  i32.const 0
                                                  local.set 8
                                                  br 15 (;@8;)
                                                end
                                                local.get 10
                                                i32.const 2
                                                i32.ne
                                                br_if 3 (;@19;)
                                                i32.const 0
                                                local.set 17
                                                i32.const 4
                                                local.set 16
                                              end
                                              local.get 5
                                              local.set 7
                                              local.get 0
                                              local.set 10
                                            end
                                            i32.const 0
                                            local.get 16
                                            i32.store offset=4278308
                                            i32.const 0
                                            local.get 7
                                            i32.const 1
                                            i32.add
                                            local.tee 5
                                            i32.store offset=81920
                                            local.get 10
                                            i32.const 1
                                            i32.add
                                            local.tee 0
                                            local.get 1
                                            i32.eq
                                            br_if 18 (;@2;)
                                            i32.const 1
                                            local.set 9
                                            local.get 0
                                            i32.load8_u offset=65536
                                            local.tee 15
                                            i32.const 34
                                            i32.eq
                                            br_if 14 (;@6;)
                                            block  ;; label = @21
                                              local.get 17
                                              i32.const 1
                                              i32.and
                                              br_if 0 (;@21;)
                                              local.get 16
                                              local.set 10
                                              br 12 (;@9;)
                                            end
                                            i32.const 0
                                            i32.const 1
                                            i32.store8 offset=4278304
                                            block  ;; label = @21
                                              local.get 15
                                              i32.const -9
                                              i32.add
                                              local.tee 18
                                              i32.const 23
                                              i32.le_u
                                              br_if 0 (;@21;)
                                              local.get 16
                                              local.set 10
                                              br 10 (;@11;)
                                            end
                                            i32.const 1
                                            local.get 18
                                            i32.shl
                                            i32.const 8388627
                                            i32.and
                                            br_if 8 (;@12;)
                                            local.get 16
                                            local.set 10
                                            br 9 (;@11;)
                                          end
                                          i32.const 0
                                          local.set 8
                                          block  ;; label = @20
                                            local.get 15
                                            i32.const 223
                                            i32.and
                                            i32.const 69
                                            i32.eq
                                            br_if 0 (;@20;)
                                            i32.const 9
                                            local.set 16
                                            br 12 (;@8;)
                                          end
                                          i32.const 9
                                          i32.const 5
                                          local.get 10
                                          i32.const -2
                                          i32.add
                                          i32.const -3
                                          i32.and
                                          select
                                          local.set 16
                                          br 11 (;@8;)
                                        end
                                        i32.const 3
                                        i32.const 9
                                        local.get 10
                                        i32.const 2
                                        i32.lt_u
                                        select
                                        local.set 16
                                        i32.const 0
                                        local.set 8
                                        br 10 (;@8;)
                                      end
                                      i32.const 1
                                      local.set 9
                                      i32.const 0
                                      local.set 8
                                      local.get 10
                                      br_if 9 (;@8;)
                                    end
                                    i32.const 3
                                    local.set 7
                                    br 9 (;@7;)
                                  end
                                  i32.const 0
                                  local.get 5
                                  i32.const 1
                                  i32.add
                                  local.tee 5
                                  i32.store offset=81920
                                  local.get 0
                                  i32.const 1
                                  i32.add
                                  local.tee 0
                                  local.get 1
                                  i32.eq
                                  br_if 13 (;@2;)
                                  block  ;; label = @16
                                    local.get 0
                                    i32.load8_u offset=65536
                                    local.tee 15
                                    i32.const 34
                                    i32.ne
                                    br_if 0 (;@16;)
                                    i32.const 0
                                    local.set 16
                                    br 10 (;@6;)
                                  end
                                  i32.const 0
                                  local.set 10
                                  local.get 17
                                  i32.eqz
                                  br_if 6 (;@9;)
                                  i32.const 1
                                  local.set 9
                                  i32.const 0
                                  local.set 10
                                  i32.const 0
                                  i32.const 1
                                  i32.store8 offset=4278304
                                  local.get 15
                                  i32.const -9
                                  i32.add
                                  local.tee 18
                                  i32.const 23
                                  i32.gt_u
                                  br_if 4 (;@11;)
                                  i32.const 1
                                  local.set 8
                                  i32.const 0
                                  local.set 7
                                  i32.const 1
                                  local.get 18
                                  i32.shl
                                  i32.const 8388627
                                  i32.and
                                  i32.eqz
                                  br_if 4 (;@11;)
                                  br 10 (;@5;)
                                end
                                i32.const 0
                                local.get 16
                                i32.store offset=4278308
                              end
                              i32.const 5
                              local.set 7
                              br 6 (;@7;)
                            end
                            i32.const 0
                            local.get 5
                            i32.const 1
                            i32.add
                            local.tee 5
                            i32.store offset=81920
                            local.get 0
                            i32.const 1
                            i32.add
                            local.tee 0
                            local.get 1
                            i32.eq
                            br_if 10 (;@2;)
                            i32.const 1
                            local.set 9
                            block  ;; label = @13
                              local.get 0
                              i32.load8_u offset=65536
                              local.tee 15
                              i32.const 34
                              i32.ne
                              br_if 0 (;@13;)
                              local.get 8
                              local.set 17
                              br 7 (;@6;)
                            end
                            block  ;; label = @13
                              local.get 8
                              i32.const 1
                              i32.and
                              br_if 0 (;@13;)
                              local.get 16
                              local.set 10
                              br 4 (;@9;)
                            end
                            i32.const 1
                            local.set 9
                            i32.const 0
                            local.set 7
                            i32.const 0
                            i32.const 1
                            i32.store8 offset=4278304
                            i32.const 9
                            local.set 10
                            block  ;; label = @13
                              local.get 16
                              i32.const 9
                              i32.ne
                              br_if 0 (;@13;)
                              i32.const 1
                              local.set 8
                              br 8 (;@5;)
                            end
                            block  ;; label = @13
                              local.get 15
                              i32.const -9
                              i32.add
                              local.tee 7
                              i32.const 23
                              i32.le_u
                              br_if 0 (;@13;)
                              local.get 16
                              local.set 10
                              br 2 (;@11;)
                            end
                            block  ;; label = @13
                              i32.const 1
                              local.get 7
                              i32.shl
                              i32.const 8388627
                              i32.and
                              br_if 0 (;@13;)
                              local.get 16
                              local.set 10
                              br 2 (;@11;)
                            end
                            i32.const 9
                            local.set 10
                            i32.const 0
                            local.set 7
                            i32.const 0
                            i32.const 9
                            i32.store offset=4278308
                            i32.const 1
                            local.set 8
                            br 7 (;@5;)
                          end
                          i32.const 0
                          i32.const 8
                          i32.store offset=4278308
                          local.get 10
                          i32.const 2
                          i32.add
                          local.set 0
                          local.get 7
                          i32.const 2
                          i32.add
                          local.set 5
                          loop  ;; label = @12
                            local.get 1
                            local.get 0
                            i32.eq
                            br_if 9 (;@3;)
                            block  ;; label = @13
                              local.get 0
                              i32.const 65536
                              i32.add
                              i32.load8_u
                              local.tee 15
                              i32.const 34
                              i32.ne
                              br_if 0 (;@13;)
                              i32.const 0
                              local.get 5
                              i32.store offset=81920
                              i32.const 1
                              local.set 9
                              i32.const 8
                              local.set 16
                              i32.const 1
                              local.set 17
                              br 7 (;@6;)
                            end
                            i32.const 0
                            i32.const 1
                            i32.store8 offset=4278304
                            block  ;; label = @13
                              local.get 15
                              i32.const -9
                              i32.add
                              local.tee 7
                              i32.const 23
                              i32.gt_u
                              br_if 0 (;@13;)
                              i32.const 1
                              local.get 7
                              i32.shl
                              i32.const 8388627
                              i32.and
                              i32.eqz
                              br_if 0 (;@13;)
                              local.get 0
                              i32.const 1
                              i32.add
                              local.set 0
                              local.get 5
                              i32.const 1
                              i32.add
                              local.set 5
                              br 1 (;@12;)
                            end
                          end
                          i32.const 0
                          local.get 5
                          i32.store offset=81920
                          i32.const 8
                          local.set 10
                        end
                        i32.const 0
                        local.set 7
                        br 3 (;@7;)
                      end
                      i32.const 0
                      local.set 11
                      i32.const 0
                      local.get 5
                      i32.const 1
                      i32.add
                      local.tee 14
                      i32.store offset=4278316
                      i32.const 0
                      i32.const 0
                      i32.store8 offset=4278304
                      i32.const 0
                      i32.const 0
                      i32.store offset=4278312
                      i32.const 0
                      local.set 9
                      i32.const 0
                      local.set 8
                      i32.const 0
                      local.set 7
                      br 4 (;@5;)
                    end
                    i32.const 2
                    local.set 7
                    br 1 (;@7;)
                  end
                  i32.const 4
                  local.set 7
                  br 0 (;@7;)
                end
              end
              block  ;; label = @6
                local.get 17
                i32.const 1
                i32.and
                i32.eqz
                br_if 0 (;@6;)
                i32.const 1
                local.set 8
                i32.const 0
                i32.const 1
                i32.store8 offset=81924
                local.get 16
                local.set 10
                i32.const 1
                local.set 7
                br 1 (;@5;)
              end
              i32.const 1
              local.set 8
              i32.const 0
              local.set 7
              i32.const 0
              i32.const 1
              i32.store8 offset=81925
              local.get 16
              local.set 10
            end
            i32.const 0
            local.get 5
            i32.const 1
            i32.add
            local.tee 5
            i32.store offset=81920
            local.get 0
            i32.const 1
            i32.add
            local.tee 0
            local.get 1
            i32.ne
            br_if 0 (;@4;)
            br 2 (;@2;)
          end
        end
        i32.const 0
        local.get 5
        i32.store offset=81920
      end
      block  ;; label = @2
        local.get 4
        br_if 0 (;@2;)
        i32.const 0
        i32.load offset=4276244
        return
      end
      block  ;; label = @2
        block  ;; label = @3
          i32.const 0
          i32.load8_u offset=81925
          i32.eqz
          br_if 0 (;@3;)
          i32.const -1
          local.set 0
          i32.const 0
          i32.load8_u offset=81924
          i32.const 1
          i32.and
          i32.eqz
          br_if 1 (;@2;)
        end
        i32.const 0
        i32.load offset=4276244
        local.set 15
        block  ;; label = @3
          block  ;; label = @4
            i32.const 0
            i32.load offset=4278312
            local.tee 0
            br_if 0 (;@4;)
            i32.const 0
            i32.load8_u offset=4278304
            i32.const 1
            i32.and
            br_if 0 (;@4;)
            local.get 15
            local.set 0
            br 1 (;@3;)
          end
          local.get 15
          i32.const 1048576
          i32.ge_u
          br_if 2 (;@1;)
          local.get 0
          i32.const 1024
          i32.ge_u
          br_if 2 (;@1;)
          block  ;; label = @4
            local.get 15
            i32.eqz
            local.get 3
            i32.and
            br_if 0 (;@4;)
            i32.const 0
            i32.load offset=4278308
            local.tee 1
            i32.eqz
            br_if 0 (;@4;)
            local.get 0
            i32.const 1
            i32.store8 offset=4276256
            block  ;; label = @5
              local.get 1
              i32.const 8
              i32.gt_u
              br_if 0 (;@5;)
              i32.const 1
              local.get 1
              i32.shl
              i32.const 404
              i32.and
              br_if 1 (;@4;)
            end
            local.get 0
            i32.const 1
            i32.store8 offset=4277280
          end
          i32.const 0
          i32.const 0
          i32.store offset=4278308
          block  ;; label = @4
            local.get 0
            i32.const 0
            i32.load offset=4276248
            i32.lt_u
            br_if 0 (;@4;)
            i32.const 0
            local.get 0
            i32.const 1
            i32.add
            i32.store offset=4276248
          end
          i32.const 0
          local.get 15
          i32.const 1
          i32.add
          local.tee 0
          i32.store offset=4276244
          local.get 15
          i32.const 2
          i32.shl
          i32.const 0
          i32.load offset=4278316
          i32.store offset=81936
        end
        i32.const 0
        local.get 5
        i32.const 1
        i32.add
        i32.store offset=4278316
        local.get 0
        i32.const 2
        i32.shl
        local.get 5
        i32.store offset=81936
        i32.const 0
        i32.const 0
        i32.store8 offset=4278304
        i32.const 0
        i32.const 0
        i32.store offset=4278312
      end
      local.get 0
      return
    end
    unreachable)
  (func (;3;) (type 0) (param i32) (result i32)
    block  ;; label = @1
      local.get 0
      i32.const 0
      i32.load offset=4276244
      i32.le_u
      br_if 0 (;@1;)
      unreachable
    end
    local.get 0
    i32.const 2
    i32.shl
    i32.load offset=81936)
  (func (;4;) (type 3) (result i32)
    i32.const 0
    i32.load offset=4276248)
  (func (;5;) (type 0) (param i32) (result i32)
    (local i32)
    i32.const 0
    local.set 1
    block  ;; label = @1
      local.get 0
      i32.const 0
      i32.load offset=4276248
      i32.ge_u
      br_if 0 (;@1;)
      block  ;; label = @2
        local.get 0
        i32.load8_u offset=4276256
        i32.const 1
        i32.ne
        br_if 0 (;@2;)
        local.get 0
        i32.load8_u offset=4277280
        i32.const 1
        i32.xor
        local.set 1
      end
      local.get 1
      return
    end
    unreachable)
  (table (;0;) 1 1 funcref)
  (memory (;0;) 66)
  (export "memory" (memory 0))
  (export "og_alloc" (func 0))
  (export "og_free" (func 1))
  (export "feed" (func 2))
  (export "at" (func 3))
  (export "width" (func 4))
  (export "numeric" (func 5)))
