import pretty_midi as pm
import csv

BiMMuDa_path = 'C:\\Users\\liam\\Downloads\\BiMMuDa-main\\BiMMuDa-main\\bimmuda_dataset\\'

data_matrix = [['Year','Placement','Length']]

for year in range(1950,2024):
    for place in range(1,6):
        try:
            midi_stream = pm.PrettyMIDI(BiMMuDa_path + str(year) + '\\' + str(place) + '\\' + str(year) + '_0' + str(place) + '_full.mid')
            data_matrix.append([year,place,midi_stream.get_end_time()])
        except:
            data_matrix.append([year,place,])

print(data_matrix)

with open('data.csv', 'w', newline='') as csvfile:
    datawriter = csv.writer(csvfile, delimiter=',',
                            quotechar="'", quoting=csv.QUOTE_MINIMAL)
    for line in data_matrix:
        datawriter.writerow(line)
