CLASS zcl_fi_amount DEFINITION
  PUBLIC FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    DATA: value TYPE dmbtrv READ-ONLY,
          waers TYPE waers  READ-ONLY.

    METHODS constructor
      IMPORTING !value TYPE dmbtrv DEFAULT 0
                waers  TYPE waers
      RAISING   zcx_fi_currency.

    METHODS is_within_range
      IMPORTING !min          TYPE dmbtrv
                !max          TYPE dmbtrv
                waers         TYPE waers
      RETURNING VALUE(result) TYPE abap_bool
      RAISING   zcx_fi_curr_conv.

    METHODS convert_to_curr
      IMPORTING waers         TYPE waers
      RETURNING VALUE(result) TYPE REF TO zcl_fi_amount
      RAISING   zcx_fi_curr_conv.

    METHODS add IMPORTING amount TYPE REF TO zcl_fi_amount
                RAISING   zcx_fi_curr_conv.

    METHODS subtract IMPORTING amount TYPE REF TO zcl_fi_amount
                     RAISING   zcx_fi_curr_conv.

    METHODS subtract_no_neg IMPORTING amount TYPE REF TO zcl_fi_amount
                            RAISING   zcx_fi_curr_conv
                                      zcx_fi_amount.

  PRIVATE SECTION.
    METHODS validate_waers IMPORTING waers TYPE waers
                           RAISING   zcx_fi_currency.
ENDCLASS.



CLASS ZCL_FI_AMOUNT IMPLEMENTATION.


  METHOD constructor.
    validate_waers( waers ).

    me->value = value.
    me->waers = waers.
  ENDMETHOD.


  METHOD is_within_range.
    DATA(amount_in_range_curr) = convert_to_curr( waers ).

    result = xsdbool(     amount_in_range_curr->value >= min
                      AND amount_in_range_curr->value <= max ).
  ENDMETHOD.


  METHOD convert_to_curr.
    DATA converted_value TYPE dmbtrv.

    TRY.
        IF waers = me->waers.
          result = me.
          RETURN.
        ENDIF.

        ##FM_SUBRC_OK
        CALL FUNCTION 'CONVERT_TO_LOCAL_CURRENCY'
          EXPORTING  date             = sy-datum
                     foreign_amount   = me->value
                     foreign_currency = me->waers
                     local_currency   = waers
          IMPORTING  local_amount     = converted_value
          EXCEPTIONS no_rate_found    = 1
                     overflow         = 2
                     no_factors_found = 3
                     no_spread_found  = 4
                     derived_2_times  = 5
                     OTHERS           = 6.

        ycx_addict_function_subrc=>raise_if_sysubrc_not_initial( 'CONVERT_TO_LOCAL_CURRENCY' ).

        result = NEW #( value = converted_value
                        waers = waers ).

      CATCH zcx_fi_curr_conv INTO DATA(conv_error).
        RAISE EXCEPTION conv_error.
      CATCH cx_root INTO DATA(diaper).
        RAISE EXCEPTION NEW zcx_fi_curr_conv( textid   = zcx_fi_curr_conv=>cant_calc_conv_rate
                                              datum    = sy-datum
                                              source   = me->waers
                                              target   = waers
                                              previous = diaper ).
    ENDTRY.
  ENDMETHOD.


  METHOD add.
    IF amount->waers = me->waers.
      me->value += amount->value.
      RETURN.
    ENDIF.

    DATA(amount_in_my_curr) = amount->convert_to_curr( me->waers ).
    me->value += amount_in_my_curr->value.
  ENDMETHOD.


  METHOD subtract.
    DATA(amount_in_my_curr) = amount->convert_to_curr( me->waers ).
    me->value -= amount_in_my_curr->value.
  ENDMETHOD.


  METHOD subtract_no_neg.
    DATA(amount_in_my_curr) = amount->convert_to_curr( me->waers ).

    IF amount_in_my_curr->value > me->value.
      RAISE EXCEPTION NEW zcx_fi_amount( textid = zcx_fi_amount=>subtract_negate ).
    ENDIF.

    me->value -= amount_in_my_curr->value.
  ENDMETHOD.


  METHOD validate_waers.
    IF waers IS INITIAL.
      RAISE EXCEPTION NEW zcx_fi_currency( textid = zcx_fi_currency=>empty ).
    ENDIF.

    TRY.
        zcl_fi_currency=>get_instance( VALUE #( waers = waers ) ).

      CATCH cx_root INTO DATA(curr_error).
        RAISE EXCEPTION NEW zcx_fi_currency( textid   = zcx_fi_currency=>undefined
                                             previous = curr_error ).
    ENDTRY.
  ENDMETHOD.
ENDCLASS.
