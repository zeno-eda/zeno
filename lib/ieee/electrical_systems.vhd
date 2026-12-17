package electrical_systems is
    subtype voltage is real;
    subtype current is real;
    nature electrical is voltage across current;
    terminal ground : electrical;
    terminal electrical_ref : electrical;
end package electrical_systems;
