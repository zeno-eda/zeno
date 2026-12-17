package fluidic_systems is
    subtype pressure is real;
    subtype volume_flow_rate is real;
    nature fluidic is pressure across volume_flow_rate;
    terminal fluidic_ref : fluidic;
end package fluidic_systems;
